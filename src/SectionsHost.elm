module SectionsHost exposing (..)

import Boundary
import Elm.Syntax.Declaration exposing (Declaration(..))
import Elm.Syntax.Node as Node exposing (Node(..))
import FastDict as Dict exposing (Dict)
import Host
import IdDict
import Interactives
import InterpreterTypes exposing (Env, Error(..), Eval, PartiallyAppliedFunction(..), Value(..))
import Result.Extra
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyBundle, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSection(..), InputSections, InteractiveElement, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), RawInteractiveValue(..), Section(..), ToBackend(..), ToFrontend(..), TypeName(..), Viewer)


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
