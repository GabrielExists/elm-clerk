module SectionsHost exposing (..)

import Boundary
import Elm
import Elm.Syntax.Declaration exposing (Declaration(..))
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.TypeInference
import FastDict as Dict exposing (Dict)
import Host
import IdDict
import Interactives
import InterpreterTypes exposing (Env, Error(..), Eval, PartiallyAppliedFunction(..), Value(..))
import Result.Extra
import Selection exposing (makeDeclarationSelection)
import ToString exposing (unpackParameterName)
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyBundle, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSection(..), InputSections, InteractiveElement, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), RawInteractiveValue(..), Section(..), Selection, Selections, ToBackend(..), ToFrontend(..), TypeName(..), Viewer)
import Utilities exposing (extractNameFromDeclaration)


applyPartiallyAppliedHost : Interactives -> PartiallyAppliedFunction -> (List Value -> Output) -> FunctionName -> Declaration -> Output
applyPartiallyAppliedHost interactives function hostFunction functionName declaration =
    let
        --patterns : List (Node Pattern)
        --patterns =
        --    extractPatternFromDeclaration declaration
        (PartiallyAppliedFunction _ alreadyApplied patterns _ _) =
            function

        maybePairs : Result OutputError ( List ( ParameterName, TypeName ), TypeName )
        maybePairs =
            Boundary.parseTogether (patterns |> List.map Node.value) declaration (List.length alreadyApplied)

        find : ( ParameterName, TypeName ) -> Result OutputError Value
        find ( parameterName, typeName ) =
            let
                maybeTypeNode : Result OutputError InteractiveElement
                maybeTypeNode =
                    IdDict.get typeName Boundary.typeNodeMap |> Result.fromMaybe (OutputError "No matching type node")

                maybeRawValue : Result OutputError RawInteractiveValue
                maybeRawValue =
                    Interactives.get ( functionName, parameterName ) interactives |> Result.fromMaybe (OutputError "No rawvalue in interactives")
            in
            Result.map2 Tuple.pair maybeTypeNode maybeRawValue
                |> Result.andThen (\( typeNode, rawValue ) -> typeNode.conversion rawValue)

        parameters : Result OutputError (List Value)
        parameters =
            maybePairs |> Result.andThen (\( list, return ) -> Result.Extra.combineMap find list)

        --(baseEnv |> updateEnvFromValues |> updateEnvFromType)
        --    |> Result.andThen (\env -> evaluate (Ok env) expression)
    in
    Result.andThen hostFunction parameters


hostFunctionList : Dict String (List Value -> Output)
hostFunctionList =
    Host.functionList
        |> Dict.fromList


generateOutputsHost : Selections -> Interactives -> IdDict FunctionName Output
generateOutputsHost selections interactives =
    IdDict.map
        (\functionName -> generateOutputHost interactives (FunctionName functionName))
        selections


generateOutputHost : Interactives -> FunctionName -> Result (List String) Selection -> Output
generateOutputHost interactives (FunctionName functionName) selectionResult =
    case selectionResult of
        Err errors ->
            errors
                |> String.join "\n"
                |> OutputError
                |> Err

        Ok selection ->
            case Dict.get functionName hostFunctionList of
                Nothing ->
                    "Couldn't find function in host function list. Wait for reload?" |> OutputError |> Err

                Just function ->
                    selection.parameters
                        |> List.map
                            (\parameter ->
                                case Interactives.get ( selection.name, parameter.parameterName ) interactives of
                                    Just interactive ->
                                        parameter.typeNode.conversion interactive

                                    Nothing ->
                                        OutputEmpty |> Err
                             --Ok (OutputValue (Int 4))
                             --("No value for " ++ unpackParameterName parameter.parameterName ++ " yet!") |> OutputError |> Err
                            )
                        |> Result.Extra.combine
                        |> Result.andThen function


evaluateSectionsHost : Selections -> ClerkFile -> ClerkFile -> Elm.TypeInference.Project -> List Section
evaluateSectionsHost selections sourceFile defaultViewersFile project =
    let
        viewersResult : Result Error ( IdDict TypeName Elm.Expression, List String )
        viewersResult =
            Selection.makeAllViewersAndName sourceFile defaultViewersFile project

        evaluatedSections =
            case viewersResult of
                Ok ( viewers, userFileName ) ->
                    sourceFile
                        |> .sections
                        |> List.map (evaluateSectionHost selections)

                Err error ->
                    [ ErrorSection [ ToString.errorToString error |> OutputError ] ]
    in
    evaluatedSections


evaluateSectionHost : Selections -> InputSection -> Section
evaluateSectionHost selections inputSection =
    case inputSection of
        DeclarationInputSection source ((Node _ declaration) as declarationNode) ->
            let
                functionNameString =
                    extractNameFromDeclaration declaration

                functionName =
                    FunctionName functionNameString
            in
            case IdDict.get functionName selections of
                Just (Ok selection) ->
                    if List.length selection.parameters == 0 then
                        EvaluatedSection source
                            (case Dict.get functionNameString hostFunctionList of
                                Just hostFunction ->
                                    hostFunction []

                                Nothing ->
                                    Err (OutputError "Host functions not yet written to file, because this constant was not found.")
                            )

                    else
                        InteractiveSection source functionName

                Just (Err errors) ->
                    InteractiveSection source functionName

                Nothing ->
                    ErrorSection [ "Section wasn't a declaration" |> OutputError ]

        CommentInputSection (Node _ markdown) ->
            makeInputCommentSectionHost markdown


makeConstant : a -> Declaration -> Maybe ( a, Constant )
makeConstant functionName declaration =
    Boundary.declarationTypeAnnotation declaration
        |> Result.map Boundary.bigAnnotationToList
        |> Result.andThen Boundary.parseReturnType
        |> Result.toMaybe
        |> Maybe.map (\typeName -> ( functionName, Types.Constant typeName ))


makeInputCommentSectionHost : Markdown -> Section
makeInputCommentSectionHost (Markdown text) =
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
