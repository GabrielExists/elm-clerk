module SectionsInterpreter exposing (..)

import Boundary
import ClerkFile exposing (fileFromClerkFile)
import Elm
import Elm.Syntax.Declaration exposing (Declaration(..))
import Elm.Syntax.Expression exposing (Expression)
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.TypeInference
import Eval.Expression
import Eval.Module
import FastDict as Dict exposing (Dict)
import IdDict
import Interactives
import InterpreterTypes exposing (Env, Error(..), Eval, PartiallyAppliedFunction(..), Value(..))
import Result.Extra
import SectionsHost exposing (hostFunctionList)
import Selection exposing (makeDeclarationSelection)
import ToString exposing (errorToString)
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyBundle, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSection(..), InputSections, InteractiveElement, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), RawInteractiveValue(..), Section(..), ToBackend(..), ToFrontend(..), TypeName(..), Viewer)
import Utilities exposing (extractNameFromDeclaration)


applyPartiallyApplied : Interactives -> PartiallyAppliedFunction -> Declaration -> Output
applyPartiallyApplied evalInteractives partiallyApplied declaration =
    let
        (PartiallyAppliedFunction baseEnv alreadyApplied patterns _ expression) =
            partiallyApplied

        maybePairs : Result OutputError ( List ( ParameterName, TypeName ), TypeName )
        maybePairs =
            Boundary.parseTogether (patterns |> List.map Node.value) declaration (List.length alreadyApplied)

        maybeValuePairs : Result OutputError (List ( ParameterName, Value ))
        maybeValuePairs =
            Boundary.parseValuesTogether (patterns |> List.map Node.value) alreadyApplied

        functionName : FunctionName
        functionName =
            extractNameFromDeclaration declaration |> FunctionName

        insertIntoEnvFromValue : ( ParameterName, Value ) -> Dict String Value -> Dict String Value
        insertIntoEnvFromValue ( ParameterName binding, value ) localValues =
            Dict.insert binding value localValues

        insertIntoEnvFromType : ( ParameterName, TypeName ) -> Dict String Value -> Result OutputError (Dict String Value)
        insertIntoEnvFromType ( ParameterName binding, typeName ) localValues =
            let
                maybeTypeNode : Maybe InteractiveElement
                maybeTypeNode =
                    IdDict.get typeName Boundary.typeNodeMap

                maybeRawValue : Maybe RawInteractiveValue
                maybeRawValue =
                    Interactives.get ( functionName, ParameterName binding ) evalInteractives

                typeNodeToValue : InteractiveElement -> RawInteractiveValue -> Result OutputError Value
                typeNodeToValue typeNode rawValue =
                    typeNode.conversion rawValue

                maybeValue : Maybe (Result OutputError Value)
                maybeValue =
                    Maybe.map2 typeNodeToValue maybeTypeNode maybeRawValue
            in
            case maybeValue of
                Just (Ok value) ->
                    Dict.insert binding value localValues |> Ok

                _ ->
                    ("Missing \"" ++ binding ++ "\"") |> OutputError |> Err

        updateEnvFromValues : Env -> Env
        updateEnvFromValues env =
            case maybeValuePairs of
                Err _ ->
                    env

                Ok pairs ->
                    { env
                        | values =
                            List.foldl
                                insertIntoEnvFromValue
                                env.values
                                pairs
                    }

        updateEnvFromType : Env -> Result OutputError Env
        updateEnvFromType env =
            case maybePairs of
                Err _ ->
                    Ok env

                Ok pairs ->
                    case
                        Result.Extra.foldlWhileOk
                            insertIntoEnvFromType
                            env.values
                            (Tuple.first pairs)
                    of
                        Ok newValues ->
                            { env
                                | values = newValues
                            }
                                |> Ok

                        Err err ->
                            Err err

        functionOutput : Result OutputError Value
        functionOutput =
            (baseEnv |> updateEnvFromValues |> updateEnvFromType)
                |> Result.andThen (\env -> evaluate (Ok env) expression)
    in
    Result.map OutputValue functionOutput


evaluateFullSource : ClerkFile -> ClerkFile -> Elm.TypeInference.Project -> FrontendModel -> FrontendModel
evaluateFullSource sourceFile defaultViewersFile project model =
    let
        maybeEnv : Result Error Env
        maybeEnv =
            Eval.Module.buildInitialEnv (fileFromClerkFile sourceFile)

        ( sections, ( functions, constants ) ) =
            evaluateSections
                True
                sourceFile
                defaultViewersFile
                project
                maybeEnv
    in
    { model
        | functions = functions
        , constants = constants
        , sections = sections
    }


evaluateSections : Bool -> ClerkFile -> ClerkFile -> Elm.TypeInference.Project -> Result Error Env -> ( List Section, ( IdDict FunctionName Types.Function, IdDict FunctionName Types.Constant ) )
evaluateSections runOnHost sourceFile defaultViewersFile project maybeEnv =
    let
        viewersResult : Result Error ( IdDict TypeName Elm.Expression, List String )
        viewersResult =
            Selection.makeAllViewersAndName sourceFile defaultViewersFile project

        ( evaluatedSections, functions, constants ) =
            case viewersResult of
                Ok ( viewers, userFileName ) ->
                    sourceFile
                        |> .sections
                        |> List.foldr
                            (\section ( list, currentFunctions, currentConstants ) ->
                                let
                                    ( value, maybeFunction, maybeConstant ) =
                                        evaluateSection runOnHost viewers project userFileName maybeEnv section

                                    newFunctions : IdDict FunctionName Function
                                    newFunctions =
                                        case maybeFunction of
                                            Just ( name, function ) ->
                                                IdDict.insert name function currentFunctions

                                            Nothing ->
                                                currentFunctions

                                    newConstants : IdDict FunctionName Constant
                                    newConstants =
                                        case maybeConstant of
                                            Just ( name, constant ) ->
                                                IdDict.insert name constant currentConstants

                                            Nothing ->
                                                currentConstants
                                in
                                ( value :: list, newFunctions, newConstants )
                            )
                            ( []
                            , IdDict.empty (\(FunctionName functionName) -> functionName)
                            , IdDict.empty (\(FunctionName functionName) -> functionName)
                            )

                Err error ->
                    ( [ ErrorSection [ ToString.errorToString error |> OutputError ] ]
                    , IdDict.empty (\(FunctionName functionName) -> functionName)
                    , IdDict.empty (\(FunctionName functionName) -> functionName)
                    )
    in
    ( evaluatedSections, ( functions, constants ) )


evaluateSection : Bool -> IdDict TypeName Elm.Expression -> Elm.TypeInference.Project -> List String -> Result Error Env -> InputSection -> ( Section, Maybe ( FunctionName, Function ), Maybe ( FunctionName, Constant ) )
evaluateSection runOnHost viewers project userFileName maybeEnv inputSection =
    case inputSection of
        DeclarationInputSection source ((Node _ declaration) as declarationNode) ->
            case makeDeclarationSelection project viewers userFileName declarationNode of
                Just ( (FunctionName functionNameString) as functionName, Ok selection ) ->
                    if (List.length selection.parameters == 0) && runOnHost then
                        ( EvaluatedSection source
                            (case Dict.get functionNameString hostFunctionList of
                                Just hostFunction ->
                                    hostFunction []

                                Nothing ->
                                    Err (OutputError "Host functions not yet written to file, because this constant was not found.")
                            )
                        , Nothing
                        , makeConstant functionName declaration
                        )

                    else
                        case evaluateName maybeEnv functionName of
                            Err error ->
                                ( EvaluatedSection source (Err error), Nothing, Nothing )

                            Ok (PartiallyApplied ((PartiallyAppliedFunction _ alreadyApplied patterns _ _) as function)) ->
                                ( InteractiveSection source functionName
                                , Just
                                    ( functionName
                                    , { function = function
                                      , declaration = declaration
                                      , pairs =
                                            selection.parameters
                                                |> List.map (\parameter -> ( parameter.parameterName, parameter.typeName ))
                                      , return = selection.return
                                      }
                                    )
                                , Nothing
                                )

                            Ok value ->
                                ( EvaluatedSection source (value |> OutputValue |> Ok)
                                , Nothing
                                , makeConstant functionName declaration
                                )

                Just ( (FunctionName functionNameString) as functionName, Err problems ) ->
                    ( ErrorSection (problems |> List.map OutputError)
                    , Nothing
                    , Nothing
                    )

                Nothing ->
                    ( ErrorSection [ "Section wasn't a declaration" |> OutputError ]
                    , Nothing
                    , Nothing
                    )

        CommentInputSection (Node _ markdown) ->
            ( makeInputCommentSection markdown, Nothing, Nothing )


evaluateName : Result Error Env -> FunctionName -> Result OutputError Value
evaluateName maybeEnv (FunctionName expressionName) =
    let
        expression : Expression
        expression =
            Elm.Syntax.Expression.FunctionOrValue
                []
                expressionName

        expressionNode : Node Expression
        expressionNode =
            Node.empty expression
    in
    evaluate maybeEnv expressionNode


evaluate : Result Error Env -> Node Expression -> Result OutputError Value
evaluate maybeEnv expressionNode =
    let
        moduleRun : Result Error Value
        moduleRun =
            case maybeEnv of
                Err e ->
                    Err e

                Ok env ->
                    let
                        ( result, _, _ ) =
                            Eval.Expression.evalExpression
                                expressionNode
                                { trace = False }
                                env
                    in
                    Result.mapError InterpreterTypes.EvalError result
    in
    moduleRun |> Result.mapError errorToString |> Result.mapError OutputError


makeConstant functionName declaration =
    Boundary.declarationTypeAnnotation declaration
        |> Result.map Boundary.bigAnnotationToList
        |> Result.andThen Boundary.parseReturnType
        |> Result.toMaybe
        |> Maybe.map (\typeName -> ( functionName, Types.Constant typeName ))


makeInputCommentSection : Markdown -> Section
makeInputCommentSection (Markdown text) =
    (let
        contents =
            String.dropLeft 2 text
     in
     if String.startsWith " " contents then
        String.dropLeft 1 contents

     else
        contents
    )
        |> Markdown
        |> MarkdownSection
