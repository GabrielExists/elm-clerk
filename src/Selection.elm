module Selection exposing (..)

import Boundary
import ClerkFile exposing (fileFromClerkFile)
import Dict as SlowDict
import Elm
import Elm.Annotation
import Elm.Package
import Elm.Parser
import Elm.Syntax.Declaration exposing (Declaration)
import Elm.Syntax.File exposing (File)
import Elm.Syntax.Module as Module
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.Syntax.Pattern exposing (Pattern)
import Elm.Syntax.TypeAnnotation exposing (TypeAnnotation)
import Elm.TypeInference
import Elm.TypeInference.InferError
import Elm.TypeInference.ProjectError exposing (ProjectError)
import Elm.TypeInference.Type
import Elm.Version
import IdDict
import InterpreterTypes exposing (Env, Error(..), Eval, PartiallyAppliedFunction(..), Value(..))
import Parser exposing (DeadEnd)
import Result.Extra
import Result.MyExtra
import ToString
import Types exposing (BackendMsg(..), ClerkFile, Code(..), Constant, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSections, InteractiveElement, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), ParameterSelection, RawInteractiveValue(..), Section(..), Selection, ToBackend(..), ToFrontend(..), TypeName(..), Viewer)
import Utilities exposing (extractNameFromDeclarationNode)


makeDeclarationSelections : ClerkFile -> ClerkFile -> Elm.TypeInference.Project -> Result Error (List ( FunctionName, Result (List String) Selection ))
makeDeclarationSelections sourceFile defaultViewersFile rawProject =
    case ( makeViewers sourceFile rawProject, makeViewers defaultViewersFile rawProject ) of
        ( Ok ( userFileName, userDeclarations, userViewers ), Ok ( _, _, defaultViewers ) ) ->
            let
                newProject : Result ProjectError Elm.TypeInference.Project
                newProject =
                    rawProject
                        |> Elm.TypeInference.addFile (fileFromClerkFile sourceFile)
                        |> Result.andThen (Elm.TypeInference.addFile (fileFromClerkFile defaultViewersFile))
            in
            case newProject of
                Ok project ->
                    userDeclarations
                        |> List.reverse
                        |> List.filterMap (makeDeclarationSelection project (IdDict.overwrite defaultViewers userViewers) userFileName)
                        |> List.reverse
                        |> Ok

                Err error ->
                    Err (InferenceProjectError error)

        ( Err leftError, _ ) ->
            Err leftError

        ( _, Err rightError ) ->
            Err rightError


makeAllViewersAndName : ClerkFile -> ClerkFile -> Elm.TypeInference.Project -> Result Error ( IdDict TypeName Elm.Expression, List String )
makeAllViewersAndName sourceFile defaultViewersFile project =
    case ( makeViewers sourceFile project, makeViewers defaultViewersFile project ) of
        ( Ok ( userFileName, _, userViewers ), Ok ( _, _, defaultViewers ) ) ->
            Ok ( IdDict.overwrite defaultViewers userViewers, userFileName )

        ( Err error, _ ) ->
            Err error

        ( _, Err error ) ->
            Err error


makeDeclarationSelection : Elm.TypeInference.Project -> IdDict TypeName Elm.Expression -> List String -> Node Declaration -> Maybe ( FunctionName, Result (List String) Selection )
makeDeclarationSelection project viewers userFileName declaration =
    case declaration |> Node.value |> extractNameFromDeclarationNode of
        Nothing ->
            Nothing

        Just (Node range name) ->
            case Elm.TypeInference.getType userFileName (Debug.log "range" range) project |> Tuple.first of
                Err error ->
                    Just ( FunctionName name, Err [ Elm.TypeInference.InferError.toString error ] )

                Ok inferredType ->
                    let
                        inferredTypeType : Elm.TypeInference.Type.Type
                        inferredTypeType =
                            inferredType

                        annotations : List TypeAnnotation
                        annotations =
                            Elm.TypeInference.Type.toTypeAnnotation inferredType
                                |> Boundary.bigAnnotationToList

                        patterns : List (Node Pattern)
                        patterns =
                            declaration
                                |> Node.value
                                |> Boundary.declarationPatterns

                        maybePairs : Result OutputError ( List ( ParameterName, TypeName ), TypeName )
                        maybePairs =
                            let
                                a =
                                    Debug.log "name" name
                            in
                            Debug.log "parseTogether" (Boundary.parseTogetherFromAnnotations (Debug.log "patterns" patterns |> List.map Node.value) annotations)

                        --annotations
                    in
                    case maybePairs of
                        Ok ( pairs, return ) ->
                            let
                                ( parameterErrors, parameterSelections ) =
                                    pairs |> List.map makeParameterSelection |> Result.MyExtra.collectBoth

                                viewerResult =
                                    Boundary.getViewerFromTypeName viewers return

                                combiner =
                                    getCombinerFromNumArgs (List.length pairs)
                            in
                            case ( viewerResult, List.concat parameterErrors ) of
                                ( Ok viewer, [] ) ->
                                    { userModule = userFileName
                                    , name = FunctionName name
                                    , combiner = combiner
                                    , parameters = parameterSelections
                                    , viewer = viewer
                                    , return = return
                                    }
                                        |> Ok
                                        |> (\x -> Just ( FunctionName name, x ))

                                ( Ok _, errors ) ->
                                    errors
                                        |> Err
                                        |> (\x -> Just ( FunctionName name, x ))

                                ( Err viewerError, errors ) ->
                                    viewerError
                                        :: errors
                                        |> Err
                                        |> (\x -> Just ( FunctionName name, x ))

                        Err (OutputError error) ->
                            Err [ error ]
                                |> (\x -> Just ( FunctionName name, x ))

                        Err OutputEmpty ->
                            Err []
                                |> (\x -> Just ( FunctionName name, x ))


makeParameterSelection : ( ParameterName, TypeName ) -> Result (List String) ParameterSelection
makeParameterSelection pair =
    let
        typeName : TypeName
        typeName =
            Debug.log "typeName in parameter selection" (Tuple.second pair)

        selectorResult : Result String Elm.Expression
        selectorResult =
            Boundary.getSelectorFromTypeName typeName

        typeNodeResult : Result String InteractiveElement
        typeNodeResult =
            IdDict.get typeName Boundary.typeNodeMap |> Result.fromMaybe ("No matching type node for " ++ (typeName |> (\(TypeName name) -> name)))

        prependError : Result error value -> List error -> List error
        prependError result list =
            case result of
                Err error ->
                    error :: list

                _ ->
                    list
    in
    case ( selectorResult, typeNodeResult ) of
        ( Ok selector, Ok typeNode ) ->
            Ok { selector = selector, typeNode = typeNode, typeName = typeName, parameterName = Tuple.first pair }

        _ ->
            []
                |> prependError selectorResult
                |> prependError typeNodeResult
                |> List.reverse
                |> Err


makeViewers : ClerkFile -> Elm.TypeInference.Project -> Result Error ( List String, List (Node Declaration), IdDict TypeName Elm.Expression )
makeViewers sourceFile project =
    let
        file : File
        file =
            fileFromClerkFile sourceFile

        maybeFileName : List String
        maybeFileName =
            file
                |> .moduleDefinition
                |> Node.value
                |> Module.moduleName

        declarations : List (Node Declaration)
        declarations =
            file
                |> .declarations

        getFunctionInput : Elm.TypeInference.Type.Type -> Maybe Elm.TypeInference.Type.Type
        getFunctionInput inputType =
            case inputType of
                Elm.TypeInference.Type.Function function ->
                    Just function.from

                _ ->
                    Nothing

        returnTypeIsHtml : Elm.TypeInference.Type.Type -> Bool
        returnTypeIsHtml inputType =
            case inputType of
                Elm.TypeInference.Type.Function function ->
                    case function.to of
                        Elm.TypeInference.Type.Named record ->
                            record.name == "Html"

                        _ ->
                            False

                _ ->
                    False

        foldy : Node String -> Result Error (IdDict TypeName Elm.Expression) -> Result Error (IdDict TypeName Elm.Expression)
        foldy (Node range name) acc =
            case acc of
                Ok dict ->
                    if String.startsWith "viewer" name then
                        case
                            Elm.TypeInference.getType maybeFileName (Debug.log "folded range" range) (Debug.log "folded project" project) |> Tuple.first
                        of
                            Ok inferredType ->
                                case
                                    ( inferredType
                                        |> getFunctionInput
                                        |> Maybe.map Elm.TypeInference.Type.toTypeAnnotation
                                        |> Maybe.map ToString.annotationToString
                                        |> Maybe.map TypeName
                                    , returnTypeIsHtml inferredType
                                    )
                                of
                                    ( Just inputType, True ) ->
                                        IdDict.insert
                                            inputType
                                            (Elm.value
                                                { importFrom = maybeFileName
                                                , name = name
                                                , annotation = Nothing
                                                }
                                            )
                                            dict
                                            |> Ok

                                    ( _, _ ) ->
                                        Ok dict

                            Err error ->
                                Err (InferenceInferError error)

                    else
                        Ok dict

                Err error ->
                    Err error

        result : Result Error (IdDict TypeName Elm.Expression)
        result =
            Debug.log
                "declarations"
                declarations
                |> List.map Node.value
                |> List.filterMap extractNameFromDeclarationNode
                |> List.foldr
                    foldy
                    (IdDict.empty (\(TypeName typeName) -> typeName) |> Ok)
    in
    case result of
        Ok createdViewers ->
            Ok ( maybeFileName, declarations, createdViewers )

        Err error ->
            Err error


makeFile : FullCode -> Result Error Elm.Syntax.File.File
makeFile (FullCode source) =
    let
        file : Result (List DeadEnd) File
        file =
            Elm.Parser.parseToFile source
    in
    Result.mapError ParsingError file


getCombinerFromNumArgs : Int -> Elm.Expression
getCombinerFromNumArgs numArgs =
    Elm.value
        { importFrom = [ "HostFunctions" ]
        , name =
            case numArgs of
                0 ->
                    "constant"

                1 ->
                    "one"

                2 ->
                    "two"

                3 ->
                    "three"

                4 ->
                    "four"

                _ ->
                    "tooManyArguments"
        , annotation = Just Elm.Annotation.int -- I need to add this somewhere in order for it to not generate an (incorrect) type signature
        }


dependencyNameToString : ( Elm.Package.Name, Elm.Version.Version ) -> String
dependencyNameToString ( name, version ) =
    Elm.Package.toString name ++ Elm.Version.toString version


maybeProject : List FullCode -> List Elm.TypeInference.Dependency -> Result Error Elm.TypeInference.Project
maybeProject sources dependencies =
    let
        result : Result Error (List File)
        result =
            Result.Extra.combine (List.map makeFile sources)
    in
    result
        |> Result.andThen
            (\files ->
                Elm.TypeInference.init
                    { directDependencies = [ "elm/core", "elm/html" ]
                    , allDependencies = dependencies
                    , sourcesToResolveAmbiguity = SlowDict.empty
                    , projectPackageName = Nothing
                    , projectFiles = files
                    }
                    |> Result.mapError InferenceProjectError
            )
