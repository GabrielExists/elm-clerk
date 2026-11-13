module GetHostText exposing (..)

import Dict as SlowDict
import Elm
import Elm.Package
import Elm.Parser
import Elm.Syntax.File exposing (File)
import Elm.TypeInference
import Elm.Version
import InterpreterTypes exposing (Env, Error(..), Eval, PartiallyAppliedFunction(..), Value(..))
import Parser exposing (DeadEnd)
import Result.Extra
import Result.MyExtra
import Selection
import Types exposing (BackendMsg(..), Code(..), Constant, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSections, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), RawInteractiveValue(..), Section(..), ToBackend(..), ToFrontend(..), TypeName(..), Viewer)


getHostText : FullCode -> FullCode -> Elm.TypeInference.Project -> String
getHostText fullSource defaultViewersSource project =
    let
        ( errors, selections ) =
            Selection.makeDeclarationSelections fullSource defaultViewersSource project
                |> List.map Tuple.second
                |> Result.MyExtra.collectBoth
    in
    selections
        |> List.map
            (\selection ->
                Elm.tuple (Elm.string (selection.name |> (\(FunctionName name) -> name)))
                    (Elm.apply
                        selection.combiner
                        ((selection.parameters
                            |> List.map .selector
                         )
                            ++ [ Elm.value
                                    { importFrom = selection.userModule
                                    , name = selection.name |> (\(FunctionName name) -> name)
                                    , annotation = Nothing
                                    }
                               , selection.viewer
                               ]
                        )
                    )
            )
        |> Elm.list
        |> Elm.declaration "functionList"
        |> List.singleton
        |> List.append (errors |> List.concat |> List.map Elm.comment)
        |> Elm.group
        |> (\fileList -> Elm.file [ "Host" ] [ fileList ])
        |> .contents


makeFile : FullCode -> Result Error Elm.Syntax.File.File
makeFile (FullCode source) =
    let
        file : Result (List DeadEnd) File
        file =
            Elm.Parser.parseToFile source
    in
    Result.mapError ParsingError file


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
