module GetHostText exposing (..)

import ClerkFile exposing (fileFromClerkFile)
import Dict as SlowDict
import Elm
import Elm.Package
import Elm.Parser
import Elm.Project exposing (Deps)
import Elm.Syntax.File exposing (File)
import Elm.TypeInference
import Elm.Version exposing (Version)
import Hash
import InterpreterTypes exposing (Env, Error(..), Eval, PartiallyAppliedFunction(..), Value(..))
import Parser exposing (DeadEnd)
import ParserFast
import Result.MyExtra
import Selection
import ToString exposing (unpackChecksum, unpackFileName)
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSections, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), RawInteractiveValue(..), Section(..), Selection, ToBackend(..), ToFrontend(..), TypeName(..), Viewer)
import Utilities exposing (makeChecksum)


getHostText : Checksum -> FileName -> List ( FunctionName, Result (List String) Selection ) -> ( String, Checksum )
getHostText sourceChecksum fileName maybeSelections =
    let
        ( errors, selections ) =
            maybeSelections
                |> List.map Tuple.second
                |> Result.MyExtra.collectBoth

        functionList : Elm.Declaration
        functionList =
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

        functionListChecksum : String
        functionListChecksum =
            Elm.file [ "Host" ] [ functionList ]
                |> .contents
                |> Hash.fromString
                |> Hash.toString

        hostFileContents : String
        hostFileContents =
            functionList
                |> List.singleton
                |> List.append (errors |> List.concat |> List.map Elm.comment)
                |> List.append
                    [ Elm.declaration "sourceChecksum" (Elm.string (unpackChecksum sourceChecksum))
                    , Elm.declaration "functionListChecksum" (Elm.string functionListChecksum)
                    , Elm.declaration "fileName" (fileName |> unpackFileName |> Elm.string |> Just |> Elm.maybe)
                    ]
                |> Elm.group
                |> (\fileList -> Elm.file [ "Host" ] [ fileList ])
                |> .contents
    in
    ( hostFileContents, Checksum functionListChecksum )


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


maybeProject : List ClerkFile -> List File -> List Elm.TypeInference.Dependency -> Deps Version -> Result Error Elm.TypeInference.Project
maybeProject preparsedClerkFiles projectSourceFiles dependencies directDependencies =
    let
        preparsedFiles : List File
        preparsedFiles =
            List.map fileFromClerkFile preparsedClerkFiles

        directDependencyNames : List String
        directDependencyNames =
            directDependencies |> List.map Tuple.first |> List.map Elm.Package.toString
    in
    Elm.TypeInference.init
        { directDependencies = directDependencyNames
        , allDependencies = dependencies
        , sourcesToResolveAmbiguity = SlowDict.empty
        , projectPackageName = Nothing
        , projectFiles = preparsedFiles ++ projectSourceFiles
        }
        |> Result.mapError InferenceProjectError
