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
import List.MyExtra
import Parser exposing (DeadEnd)
import ParserFast
import Result.MyExtra
import Selection
import ToString exposing (unpackChecksum, unpackFileName)
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSections, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), PackageName, ParameterName(..), RawInteractiveValue(..), Section(..), Selection, ToBackend(..), ToFrontend(..), TypeName(..), Viewer)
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
    Elm.Package.toString name ++ "@" ++ Elm.Version.toString version


maybeProject : List File -> List Elm.TypeInference.Dependency -> Deps Version -> List ( PackageName, File ) -> Result Error Elm.TypeInference.Project
maybeProject projectSourceFiles dependencies directDependencies depDisambiguatingFiles =
    let
        directDependencyNames : List String
        directDependencyNames =
            directDependencies |> List.map Tuple.first |> List.map Elm.Package.toString

        groups : List ( PackageName, List ( PackageName, File ) )
        groups =
            depDisambiguatingFiles
                |> List.sortBy Tuple.first
                |> List.MyExtra.groupBy Tuple.first

        disambiguatingDict : SlowDict.Dict PackageName (List File)
        disambiguatingDict =
            depDisambiguatingFiles
                |> List.sortBy Tuple.first
                |> List.MyExtra.groupBy Tuple.first
                |> List.map (\( packageName, files ) -> ( packageName, List.map Tuple.second files ))
                |> SlowDict.fromList

        c =
            Debug.log "hellothere2" (groups |> List.map (\( groupName, list ) -> groupName ++ ": " ++ String.fromInt (List.length list)))

        b =
            Debug.log "hellothere" (disambiguatingDict |> SlowDict.map (\key value -> key ++ ": " ++ String.fromInt (List.length value)))
    in
    Elm.TypeInference.init
        { --directDependencies = Debug.log "directDependencyNames" directDependencyNames --[ "elm/core", "elm/html", "elmcraft/core-extra", "GabrielExists/elm-clerk" ]
          directDependencies =
            [ "Evelios/elm-hash"
            , "Janiczek/elm-syntax-type-inference"
            , "dillonkearns/elm-markdown"
            , "elm/browser"
            , "elm/bytes"
            , "elm/core"
            , "elm/html"
            , "elm/http"
            , "elm/json"
            , "elm/parser"
            , "elm/project-metadata-utils"
            , "elm/regex"
            , "elm/url"
            , "elm/virtual-dom"
            , "elmcraft/core-extra"
            , "jmpavlick/elm-ui-markdown"
            , "lamdera/codecs"
            , "lamdera/core"
            , "mdgriffith/elm-codegen"
            , "mdgriffith/elm-ui"
            , "micahhahn/elm-safe-recursion"
            , "miniBill/elm-fast-dict"
            , "miniBill/elm-rope"
            , "miniBill/elm-unicode"
            , "rtfeldman/elm-hex"
            , "stil4m/elm-syntax"
            , "terezka/elm-charts"
            , "the-sett/elm-pretty-printer"
            , "the-sett/elm-syntax-dsl"
            , "GabrielExists/elm-clerk"
            ]
        , allDependencies = Debug.log "dependencies" dependencies
        , sourcesToResolveAmbiguity = Debug.log "disambiguatingDict" disambiguatingDict
        , projectPackageName = Nothing
        , projectFiles = projectSourceFiles
        }
        |> Result.mapError InferenceProjectError
