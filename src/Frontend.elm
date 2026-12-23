module Frontend exposing (Model, app)

import Boundary
import Browser exposing (UrlRequest(..))
import Browser.Dom
import Browser.Navigation as Nav
import Chart as C
import Chart.Attributes as CA
import ClerkFile exposing (fileFromClerkFile, parseFile)
import Cmd.Extra exposing (add, pure, with)
import Common exposing (notifyIn)
import Dict as SlowDict
import Element exposing (Attribute, Element, clipX, el, fill, height, maximum, paddingEach, paragraph, scrollbarX, scrollbarY, shrink, text, width)
import Element.Background
import Element.Font as Font
import Element.Input
import Element.Lazy
import Elm.Docs
import Elm.Package
import Elm.Parser
import Elm.Project exposing (Project(..))
import Elm.Syntax.File
import Elm.Syntax.Node exposing (Node(..))
import Elm.TypeInference
import Elm.TypeInference.ProjectError exposing (ProjectError(..))
import Elm.Version
import FastDict as Dict exposing (Dict)
import FastSet as Set
import GetHostText exposing (dependencyNameToString, getHostText, maybeProject)
import Hash
import Host
import Html
import Html.Attributes
import Http
import IdDict
import Interactives
import InterpreterTypes exposing (Env, Error(..), Eval, PartiallyAppliedFunction(..), Value(..))
import Json.Decode
import Kernel
import Kernel.Html
import Lamdera exposing (sendToBackend)
import List.MyExtra
import Markdown.Parser
import Markdown.Renderer
import Markdown.Renderer.ElmUi
import Maybe.Extra
import Result.Extra
import Result.MyExtra
import SectionsHost exposing (generateOutputHost)
import SectionsInterpreter exposing (makeInputCommentSection)
import Selection
import Task exposing (Task)
import ToString exposing (errorToString, httpErrorToString, unpackChecksum, unpackFileName, unpackFilePath, unpackFunctionName)
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyBundle, DependencyName, FileName(..), FilePath(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSection(..), InputSections, InteractiveElement, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), PackageName, ParameterName(..), RawInteractiveValue(..), Section(..), Selection, Selections, ToBackend(..), ToFrontend(..), TypeName(..), Viewer)
import UI.Source as Source
import Url
import Utilities exposing (checksumEqual, makeChecksum)
import Value



-- MAIN


type alias Model =
    FrontendModel


app =
    Lamdera.frontend
        { init = init
        , onUrlRequest = UrlClicked
        , onUrlChange = UrlChanged
        , update = update
        , updateFromBackend = updateFromBackend
        , subscriptions = \_ -> Sub.none
        , view = view
        }


init : Url.Url -> Nav.Key -> ( Model, Cmd FrontendMsg )
init _ key =
    ( { key = key
      , currentFileName = Nothing
      , sourceFile = Nothing
      , sourceChecksum = Nothing
      , defaultViewersFile = Nothing
      , errors = []
      , fileList = []
      , sections = []
      , interactives = Interactives.empty
      , interpreterFunctions = IdDict.empty (\(FunctionName functionName) -> functionName)
      , selections = IdDict.empty (\(FunctionName functionName) -> functionName)
      , outputs = IdDict.empty (\(FunctionName functionName) -> functionName)
      , reloadRequests = IdDict.empty (\(FunctionName functionName) -> functionName)
      , depMainProject = Nothing
      , depTotalDependencies = 0
      , dependencies = []
      , depTotalProjectSources = 0
      , depProjectSources = []
      , depTotalDisambiguating = 0
      , depDisambiguatingFiles = []
      , depDisambiguatingRequested = Set.empty
      , depInferenceProject = Nothing
      }
    , Cmd.batch
        [ Http.get
            { url = "/_x/list/pages/"
            , expect = Http.expectJson GotList (Json.Decode.list Json.Decode.string)
            }
        , sendToBackend Startup1RequestStored
        , notifyIn PollScroll 4000
        , notifyIn PollRefresh 2000
        ]
    )


update : FrontendMsg -> Model -> ( Model, Cmd FrontendMsg )
update msg model =
    case msg of
        UrlClicked urlRequest ->
            case urlRequest of
                Internal url ->
                    ( model
                    , Nav.pushUrl model.key (Url.toString url)
                    )

                External url ->
                    ( model
                    , Nav.load url
                    )

        UrlChanged _ ->
            pure model

        NoOpFrontendMsg ->
            pure model

        Startup3FetchedFile result ->
            case result of
                Ok source ->
                    case parseFile (FullCode source) of
                        Ok sourceFile ->
                            pure
                                { model
                                    | sourceFile = sourceFile |> Just
                                    , sections = simpleSectionsFromClerkFile sourceFile
                                    , sourceChecksum = source |> FullCode |> makeChecksum |> Just
                                }
                                |> add
                                    (Http.get { url = "/_x/read/elm.json", expect = Http.expectJson Startup4FetchedElmJson Elm.Project.decoder })

                        Err deadEnds ->
                            deadEnds
                                |> ToString.deadEndsToStrings
                                |> String.join "\n"
                                |> handleTextError model "Startup3FetchedFile"
                                |> add
                                    (Http.get { url = "/_x/read/elm.json", expect = Http.expectJson Startup4FetchedElmJson Elm.Project.decoder })

                Err error ->
                    handleHtmlError model "Startup3FetchedFile" error
                        |> add
                            (Http.get { url = "/_x/read/elm.json", expect = Http.expectJson Startup4FetchedElmJson Elm.Project.decoder })

        Startup4FetchedElmJson result ->
            case result of
                Ok project ->
                    case project of
                        Elm.Project.Application ({ elm, dirs, depsDirect, depsIndirect, testDepsDirect, testDepsIndirect } as applicationInfo) ->
                            let
                                --makeUrl : ( Elm.Package.Name, Elm.Version.Version ) -> String
                                --makeUrl ( name, version ) =
                                --    "https://package.elm-lang.org/packages/"
                                --        ++ Elm.Package.toString name
                                --        ++ "/"
                                --        ++ Elm.Version.toString version
                                --        ++ "/docs.json"
                                makeUrl : Maybe String -> ( ( Elm.Package.Name, Elm.Version.Version ), String ) -> String
                                makeUrl maybeCustomPath ( ( name, version ), fileName ) =
                                    case maybeCustomPath of
                                        Just customPath ->
                                            "/_x/read/" ++ customPath ++ fileName

                                        Nothing ->
                                            "/_x/read/elm-stuff/libraries/"
                                                ++ Elm.Package.toString name
                                                ++ "/"
                                                ++ Elm.Version.toString version
                                                ++ "/"
                                                ++ fileName

                                --"docs.json"
                                makeRequest : Maybe String -> DependencyName -> ( String, Task Http.Error DependencyBundle )
                                makeRequest customPath name =
                                    ( dependencyNameToString name
                                    , Task.map2 (\a b -> { name = name, project = a, docs = b })
                                        (httpTaskGet
                                            { url = makeUrl customPath ( name, "elm.json" )
                                            , resolver = jsonResolver Elm.Project.decoder
                                            }
                                        )
                                        (httpTaskGet
                                            { url = makeUrl customPath ( name, "docs.json" )
                                            , resolver = jsonResolver (Json.Decode.list Elm.Docs.decoder)
                                            }
                                        )
                                    )

                                dependencyCmds : List (Cmd FrontendMsg)
                                dependencyCmds =
                                    List.concat [ depsDirect, depsIndirect ]
                                        |> List.map (makeRequest Nothing)
                                        |> List.append
                                            (Maybe.map2
                                                Tuple.pair
                                                (Elm.Package.fromString "GabrieExists/elm-clerk")
                                                (Elm.Version.fromTuple ( 0, 0, 1 ))
                                                |> Maybe.map (makeRequest (Just ""))
                                                |> Maybe.map List.singleton
                                                |> Maybe.withDefault []
                                            )
                                        |> List.MyExtra.deduplicateByKey Tuple.first
                                        |> List.map (\( name, task ) -> task |> Task.attempt (Startup5FetchedDependency name))

                                projectSourceCmds : List (Cmd FrontendMsg)
                                projectSourceCmds =
                                    projectSourceFileNames
                                        |> List.map FilePath
                                        |> List.map (taskRequestFileToFile Startup5FetchedProjectSource)
                            in
                            ( { model
                                | dependencies = []
                                , depTotalDependencies = List.length dependencyCmds
                                , depTotalProjectSources = List.length projectSourceCmds
                                , depMainProject = Just applicationInfo
                              }
                            , (dependencyCmds ++ projectSourceCmds) |> Cmd.batch
                            )

                        Elm.Project.Package _ ->
                            handleTextError model "Startup4FetchedElmJson" "Found an elm.json that was a package, expected this project to be an application"

                Err error ->
                    handleHtmlError model "Startup4FetchedElmJson" error

        Startup5FetchedDependency dependencyName result ->
            case result of
                Ok dependency ->
                    let
                        newDependencies : List DependencyBundle
                        newDependencies =
                            dependency :: model.dependencies

                        newModel : Model
                        newModel =
                            { model | dependencies = newDependencies }
                    in
                    if
                        List.length newModel.dependencies
                            == newModel.depTotalDependencies
                            && List.length newModel.depProjectSources
                            == newModel.depTotalProjectSources
                    then
                        pure newModel
                            |> add
                                (Http.get
                                    { url = "/_x/read/src/DefaultViewers.elm"
                                    , expect = Http.expectString Startup6FetchedDefaults
                                    }
                                )

                    else
                        pure newModel

                Err error ->
                    { model
                        | errors =
                            ("Startup5FetchedDependency: Failed reading dependency "
                                ++ dependencyName
                                ++ ": "
                                ++ httpErrorToString error
                                ++ "\nHave you run prepare.py to put your dependencies in the elm-stuff folder?"
                            )
                                :: model.errors
                    }
                        |> pure

        Startup5FetchedProjectSource filePath result ->
            case result of
                Ok projectSource ->
                    let
                        newProjectSources : List Elm.Syntax.File.File
                        newProjectSources =
                            projectSource :: model.depProjectSources

                        newModel : Model
                        newModel =
                            { model | depProjectSources = newProjectSources }
                    in
                    if
                        List.length newModel.dependencies
                            == newModel.depTotalDependencies
                            && List.length newModel.depProjectSources
                            == newModel.depTotalProjectSources
                    then
                        pure newModel
                            |> add
                                (Http.get
                                    { url = "/_x/read/src/DefaultViewers.elm"
                                    , expect = Http.expectString Startup6FetchedDefaults
                                    }
                                )

                    else
                        pure newModel

                Err error ->
                    { model
                        | errors =
                            ("Startup5FetchedProjectSource: Failed reading project source when reading "
                                ++ unpackFilePath filePath
                                ++ ": "
                                ++ httpErrorToString error
                                ++ "\nCheck the paths at the bottom of Frontend.elm"
                            )
                                :: model.errors
                    }
                        |> pure

        Startup6FetchedDefaults result ->
            case result of
                Ok defaultViewerText ->
                    case parseFile (FullCode defaultViewerText) of
                        Ok defaultViewersFile ->
                            pure
                                { model
                                    | defaultViewersFile = defaultViewersFile |> Just
                                }
                                |> add (notifyIn Open3CreateProject 20)

                        Err deadEnds ->
                            deadEnds
                                |> ToString.deadEndsToStrings
                                |> handleTextErrors model "Startup6FetchedDefaults"

                Err error ->
                    handleHtmlError model "Startup6FetchedDefaults" error

        Open1FileName fileName ->
            ( model
            , requestPage fileName
            )

        Open2FetchedFile fileName result ->
            case result of
                Ok source ->
                    let
                        checksum =
                            makeChecksum (FullCode source)
                    in
                    if checksum |> Just |> checksumEqual model.sourceChecksum |> not then
                        case parseFile (FullCode source) of
                            Ok sourceFile ->
                                if model.currentFileName /= Just fileName then
                                    ( { model
                                        | currentFileName = Just fileName
                                        , sourceFile = Just sourceFile
                                        , sourceChecksum = Just checksum
                                        , sections = simpleSectionsFromClerkFile sourceFile
                                      }
                                    , Cmd.batch
                                        [ notifyIn Open3CreateProject 20
                                        ]
                                    )

                                else
                                    ( { model
                                        | currentFileName = Just fileName
                                        , sourceFile = sourceFile |> Just
                                        , sourceChecksum = Just checksum
                                      }
                                    , Cmd.batch
                                        [ notifyIn Open3CreateProject 20
                                        ]
                                    )

                            Err deadEnds ->
                                deadEnds
                                    |> ToString.deadEndsToStrings
                                    |> handleTextErrors model "Open2FetchedFile"

                    else
                        pure model

                Err error ->
                    handleHtmlError model "Open2FetchedFile" error

        Open3CreateProject ->
            case model.defaultViewersFile of
                Nothing ->
                    ( model, notifyIn Open3CreateProject 500 )

                Just defaultViewersFile ->
                    case ( model.sourceFile, model.depMainProject ) of
                        ( Just sourceFile, Just mainProjectJson ) ->
                            let
                                extractDirectDeps : Project -> List String
                                extractDirectDeps project =
                                    case project of
                                        Application applicationInfo ->
                                            applicationInfo.depsDirect
                                                |> List.map Tuple.first
                                                |> List.map Elm.Package.toString

                                        Package packageInfo ->
                                            packageInfo.deps
                                                |> List.map Tuple.first
                                                |> List.map Elm.Package.toString

                                dependencies : List Elm.TypeInference.Dependency
                                dependencies =
                                    model.dependencies
                                        |> List.map
                                            (\bundle ->
                                                { name = bundle.name |> Tuple.first |> Elm.Package.toString
                                                , dependencies = extractDirectDeps bundle.project
                                                , modules = bundle.docs
                                                }
                                            )

                                projectResult : Result Error Elm.TypeInference.Project
                                projectResult =
                                    maybeProject model.depProjectSources dependencies mainProjectJson.depsDirect model.depDisambiguatingFiles
                            in
                            case projectResult of
                                Ok project ->
                                    let
                                        pair =
                                            pure
                                                { model
                                                    | depInferenceProject = Just project
                                                    , errors = "Got ok project!" :: model.errors
                                                }
                                    in
                                    case model.currentFileName of
                                        Just _ ->
                                            pair
                                                |> add (notifyIn Open5CreateSelections 10)

                                        Nothing ->
                                            pair

                                -- Do something fun with mainProjectJson.depsDirect in order to get the version numbers, in order to get the path, for examples
                                -- chain-partners/elm-bignum = [src/Integer.elm],
                                -- should map to
                                -- elm-stuff/libraries/chain-partners/elm-bignum/1.0.1/src/Integer.elm
                                --
                                -- Full error: Open3: Need package sources { chain-partners/elm-bignum = [src/Integer.elm], danhandrea/elm-time-extra = [src/Day.elm, src/Hour.elm, src/Millis.elm, src/Minute.elm, src/Second.elm, src/Year.elm], dillonkearns/elm-markdown = [src/Markdown/HtmlRenderer.elm], elm/url = [src/Url/Parser/Internal.elm], mdgriffith/elm-codegen = [src/Internal/Arg.elm, src/Internal/Branch.elm, src/Internal/Compiler.elm], mdgriffith/elm-ui = [src/Element.elm, src/Internal/Model.elm], miniBill/elm-fast-dict = [src/Internal.elm], stil4m/elm-syntax = [src/Elm/Internal/RawFile.elm], terezka/elm-charts = [src/Chart.elm, src/Internal/Coordinates.elm, src/Internal/Events.elm, src/Internal/Helpers.elm, src/Internal/Item.elm, src/Internal/Many.elm, src/Internal/Property.elm, src/Internal/Svg.elm], the-sett/elm-pretty-printer = [src/Internals.elm], the-sett/elm-syntax-dsl = [src/Elm/Comments.elm] }
                                --
                                Err ((InferenceProjectError (NeedPackageSources requestedFiles)) as error) ->
                                    let
                                        packageToVersion : Dict String String
                                        packageToVersion =
                                            (mainProjectJson.depsDirect ++ mainProjectJson.depsIndirect)
                                                |> List.map (\( first, second ) -> ( Elm.Package.toString first, Elm.Version.toString second ))
                                                |> Dict.fromList

                                        requestedPaths : List (Result String ( String, FilePath ))
                                        requestedPaths =
                                            requestedFiles
                                                |> SlowDict.toList
                                                |> List.concatMap (\( packageName, fileNames ) -> List.map (Tuple.pair packageName) fileNames)
                                                |> List.map
                                                    (\( packageName, fileName ) ->
                                                        Dict.get packageName packageToVersion
                                                            |> Result.fromMaybe ("Couldn't find version for " ++ packageName ++ " in dependencies.")
                                                            |> Result.map
                                                                (\version ->
                                                                    ( packageName
                                                                    , "elm-stuff/libraries/"
                                                                        ++ packageName
                                                                        ++ "/"
                                                                        ++ version
                                                                        ++ "/"
                                                                        ++ fileName
                                                                        |> FilePath
                                                                    )
                                                                )
                                                    )
                                                |> List.filter
                                                    (\pair ->
                                                        pair
                                                            |> Result.map (\( _, filePath ) -> Set.member (unpackFilePath filePath) model.depDisambiguatingRequested)
                                                            |> Result.map not
                                                            |> Result.withDefault True
                                                    )

                                        ( disambiguatingErrors, disambiguatingCmds ) =
                                            requestedPaths
                                                |> List.map
                                                    (Result.map (\( packageName, filePath ) -> taskRequestFileToFile (Open4FetchedDisambiguatingFile packageName) filePath))
                                                |> Result.MyExtra.collectBoth

                                        newRequestedPaths : List String
                                        newRequestedPaths =
                                            requestedPaths
                                                |> List.filterMap Result.toMaybe
                                                |> List.map Tuple.second
                                                |> List.map unpackFilePath

                                        newModel : Model
                                        newModel =
                                            { model
                                                | depTotalDisambiguating = model.depTotalDisambiguating + List.length disambiguatingCmds
                                                , depDisambiguatingRequested = Set.union model.depDisambiguatingRequested (Set.fromList newRequestedPaths)
                                                , errors = disambiguatingErrors ++ model.errors
                                            }
                                    in
                                    if List.isEmpty disambiguatingCmds then
                                        pure { newModel | errors = ("Open3CreateSelections sending: " ++ errorToString error) :: newModel.errors }

                                    else
                                        ( newModel
                                          --{ newModel
                                          --| errors = "Requesting disambiguations!" :: newModel.errors
                                          --}
                                        , disambiguatingCmds |> Cmd.batch
                                        )

                                Err error ->
                                    pure
                                        { model
                                            | errors = ("Open3CreateSelections: " ++ errorToString error) :: model.errors
                                        }

                        _ ->
                            { model | errors = "Open3CreateSelections: Tried to make selections when there was no source yet" :: model.errors } |> pure

        Open4FetchedDisambiguatingFile packageName filePath result ->
            case result of
                Ok newFile ->
                    let
                        newDisambiguating : List ( Types.PackageName, Elm.Syntax.File.File )
                        newDisambiguating =
                            ( packageName, newFile )
                                :: model.depDisambiguatingFiles

                        newModel : Model
                        newModel =
                            { model
                                | depDisambiguatingFiles = newDisambiguating

                                --, errors =
                                --    ("Receiving file, for package  "
                                --        ++ packageName
                                --        ++ ", from path "
                                --        ++ unpackFilePath filePath
                                --    )
                                --        :: model.errors
                            }
                    in
                    if List.length newModel.depDisambiguatingFiles == newModel.depTotalDisambiguating then
                        pure newModel
                            |> add
                                (notifyIn Open3CreateProject 20)

                    else
                        pure newModel

                Err error ->
                    { model
                        | errors =
                            ("Open4FetchedDisambiguatingFile: Failed reading project source when reading file "
                                ++ unpackFilePath filePath
                                ++ " for package "
                                ++ packageName
                                ++ ": "
                                ++ httpErrorToString error
                                ++ "We couldn't read one of the sources typeinference requested"
                            )
                                :: model.errors
                    }
                        |> pure

        Open5CreateSelections ->
            case ( ( model.sourceFile, model.sourceChecksum, model.currentFileName ), model.defaultViewersFile, model.depInferenceProject ) of
                ( ( Just sourceFile, Just sourceChecksum, Just fileName ), Just defaultViewersFile, Just rawProject ) ->
                    let
                        newProject : Result ProjectError Elm.TypeInference.Project
                        newProject =
                            rawProject
                                |> Elm.TypeInference.addFile (fileFromClerkFile sourceFile)
                                |> Result.andThen (Elm.TypeInference.addFile (fileFromClerkFile defaultViewersFile))
                    in
                    case newProject of
                        Err error ->
                            handleError model "Open5CreateSelections" (InferenceProjectError error)

                        Ok project ->
                            case Selection.makeDeclarationSelections sourceFile defaultViewersFile project of
                                Err error ->
                                    handleError model "Open5CreateSelections make " error

                                Ok maybeSelections ->
                                    let
                                        selections : Selections
                                        selections =
                                            IdDict.fromList unpackFunctionName maybeSelections

                                        newModel : Model
                                        newModel =
                                            { model
                                                | selections = selections
                                                , outputs = SectionsHost.generateOutputsHost selections model.interactives
                                                , sections = SectionsHost.evaluateSectionsHost selections sourceFile defaultViewersFile project
                                            }

                                        ( hostContents, newFunctionListChecksum ) =
                                            getHostText sourceChecksum fileName maybeSelections
                                    in
                                    if unpackChecksum newFunctionListChecksum == Host.functionListChecksum then
                                        pure newModel

                                    else
                                        ( newModel
                                        , Http.post
                                            { url = "/_x/write/src/Host.elm"
                                            , body = Http.stringBody "application/text" hostContents
                                            , expect = Http.expectWhatever Open6WroteHost
                                            }
                                        )

                --( SectionsInterpreter.evaluateFullSource sourceFile defaultViewersFile project model
                _ ->
                    handleTextError model "Open5AttemptCalculation" "Missing source or default viewers file or source checksum or inference project at calculation. They should always be filled at this point."

        Open6WroteHost _ ->
            pure model

        GotList result ->
            case result of
                Ok list ->
                    ( { model
                        | fileList =
                            list
                                |> List.filter (String.endsWith ".elm")
                                |> List.filter (\x -> not (String.endsWith "Host.elm" x))
                                |> List.map FileName
                      }
                    , Cmd.none
                    )

                Err error ->
                    handleHtmlError model "GotList" error

        InteractiveUpdated names value ->
            let
                newInteractives : Interactives
                newInteractives =
                    Interactives.insert names value model.interactives

                functionName =
                    Tuple.first names

                requestIndex : Int
                requestIndex =
                    IdDict.get functionName model.reloadRequests
                        |> Maybe.withDefault 0
                        |> (\x -> x + 1)
            in
            ( { model
                | interactives = newInteractives
                , reloadRequests = IdDict.insert functionName requestIndex model.reloadRequests
              }
            , Cmd.batch
                [ sendToBackend (InteractivesToBackend newInteractives)
                , notifyIn (ReloadFunction functionName requestIndex) 100
                ]
            )

        --case ( IdDict.isEmpty model.interpreterFunctions, Maybe.Extra.isJust model.sourceFile, IdDict.isEmpty model.outputs ) of
        --    ( False, True, True ) ->
        --        let
        --            newOutputs =
        --                IdDict.map
        --                    (\_ { function, declaration } ->
        --                        SectionsInterpreter.applyPartiallyApplied model.interactives function declaration
        --                    )
        --                    model.interpreterFunctions
        --        in
        --        pure { model | outputs = newOutputs }
        --
        --    _ ->
        --        pure model
        ReloadFunction functionName requestIndex ->
            if requestIndex == (IdDict.get functionName model.reloadRequests |> Maybe.withDefault 0) then
                let
                    newOutput : Result OutputError OutputValue
                    newOutput =
                        IdDict.get functionName model.selections
                            |> Result.fromMaybe ("Couldn't find parse results for function " ++ unpackFunctionName functionName ++ "." |> OutputError)
                            |> Result.andThen (generateOutputHost model.interactives functionName)
                in
                ( { model | outputs = IdDict.insert functionName newOutput model.outputs }, Cmd.none )

            else
                pure model

        --if requestIndex == (IdDict.get functionName model.reloadRequests |> Maybe.withDefault 0) then
        --    let
        --        newOutput : Result OutputError OutputValue
        --        newOutput =
        --            calculateOutput
        --                True
        --                model.interactives
        --                model.interpreterFunctions
        --                functionName
        --    in
        --    ( { model | outputs = IdDict.insert functionName newOutput model.outputs }, Cmd.none )
        --
        --else
        --    pure model
        PollScroll ->
            let
                checkViewport : Cmd FrontendMsg
                checkViewport =
                    Task.perform (\viewport -> NewScroll viewport.viewport.y) Browser.Dom.getViewport
            in
            ( model, Cmd.batch [ checkViewport, notifyIn PollScroll 5000 ] )

        PollRefresh ->
            let
                pair =
                    with (notifyIn PollRefresh 4000) model
            in
            case model.currentFileName of
                Just (FileName fileName) ->
                    pair
                        |> add
                            (Http.get
                                { url = "/_x/read/pages/" ++ fileName
                                , expect = Http.expectString (Open2FetchedFile (FileName fileName))
                                }
                            )

                Nothing ->
                    pair

        NewScroll y ->
            pure model
                |> add (sendToBackend (NewScrollToBackend y))

        NoOp ->
            pure model


updateFromBackend : ToFrontend -> Model -> ( Model, Cmd FrontendMsg )
updateFromBackend msg model =
    case msg of
        NoOpToFrontend ->
            ( model, Cmd.none )

        Startup2StoredToFrontend { interactives, scroll } ->
            ( { model
                | interactives = interactives
                , currentFileName = Host.fileName |> Maybe.map FileName
              }
            , Cmd.batch
                [ Task.perform (\_ -> NoOp) (Browser.Dom.setViewport 0 scroll)
                , case Host.fileName of
                    Just currentFileName ->
                        Http.get
                            { url = "/_x/read/pages/" ++ currentFileName
                            , expect = Http.expectString Startup3FetchedFile
                            }

                    Nothing ->
                        Http.get { url = "/_x/read/elm.json", expect = Http.expectJson Startup4FetchedElmJson Elm.Project.decoder }
                ]
            )


httpTaskGet :
    { url : String
    , resolver : Http.Resolver x a
    }
    -> Task x a
httpTaskGet r =
    Http.task
        { method = "GET"
        , headers = []
        , url = r.url
        , body = Http.emptyBody
        , resolver = r.resolver
        , timeout = Nothing
        }


textResolver : Http.Resolver Http.Error String
textResolver =
    Http.stringResolver toHttpError


jsonResolver : Json.Decode.Decoder value -> Http.Resolver Http.Error value
jsonResolver decoder =
    Http.stringResolver
        (\response ->
            case toHttpError response of
                Ok body ->
                    Json.Decode.decodeString decoder body
                        |> Result.mapError Json.Decode.errorToString
                        |> Result.mapError Http.BadBody

                Err error ->
                    Err error
        )


toHttpError : Http.Response value -> Result Http.Error value
toHttpError response =
    case response of
        Http.GoodStatus_ _ body ->
            Ok body

        Http.BadUrl_ string ->
            Http.BadUrl string |> Err

        Http.Timeout_ ->
            Http.Timeout |> Err

        Http.NetworkError_ ->
            Http.NetworkError |> Err

        Http.BadStatus_ metadata _ ->
            Http.BadStatus metadata.statusCode |> Err


requestPage : FileName -> Cmd FrontendMsg
requestPage ((FileName fileNameText) as fileName) =
    Http.get
        { url = "/_x/read/pages/" ++ fileNameText
        , expect = Http.expectString (Open2FetchedFile fileName)
        }


handleHtmlError : FrontendModel -> String -> Http.Error -> ( FrontendModel, Cmd msg )
handleHtmlError model stepName error =
    ( { model
        | errors =
            (stepName
                ++ ": "
                ++ httpErrorToString error
            )
                :: model.errors
      }
    , Cmd.none
    )


handleTextError : FrontendModel -> String -> String -> ( FrontendModel, Cmd msg )
handleTextError model stepName text =
    ( { model
        | errors =
            (stepName
                ++ ": "
                ++ text
            )
                :: model.errors
      }
    , Cmd.none
    )


handleTextErrors : FrontendModel -> String -> List String -> ( FrontendModel, Cmd msg )
handleTextErrors model stepName texts =
    ( { model
        | errors =
            (texts
                |> List.map
                    (\text ->
                        stepName
                            ++ ": "
                            ++ text
                    )
            )
                ++ model.errors
      }
    , Cmd.none
    )


handleError : FrontendModel -> String -> Error -> ( FrontendModel, Cmd msg )
handleError model stepName error =
    ( { model
        | errors =
            (stepName
                ++ ": "
                ++ errorToString error
            )
                :: model.errors
      }
    , Cmd.none
    )


simpleSectionsFromClerkFile : ClerkFile -> List Section
simpleSectionsFromClerkFile clerkFile =
    clerkFile.sections
        |> List.map
            (\section ->
                case section of
                    CommentInputSection (Node _ markdown) ->
                        makeInputCommentSection markdown

                    DeclarationInputSection code _ ->
                        CodeSection code
            )


calculateOutput : Bool -> Interactives -> IdDict FunctionName Function -> FunctionName -> Output
calculateOutput runOnHost interactives functions ((FunctionName functionNameString) as functionName) =
    case IdDict.get functionName functions of
        Just { function, declaration } ->
            if not runOnHost then
                SectionsInterpreter.applyPartiallyApplied interactives function declaration

            else
                case Dict.get functionNameString SectionsHost.hostFunctionList of
                    Just hostFunction ->
                        SectionsHost.applyPartiallyAppliedHost interactives function hostFunction functionName declaration

                    Nothing ->
                        OutputError "Couldn't load function on host" |> Err

        Nothing ->
            OutputError "No function stored with this name! This is an internal error." |> Err


taskRequestFileToFile : (FilePath -> Result Http.Error Elm.Syntax.File.File -> msg) -> FilePath -> Cmd msg
taskRequestFileToFile command path =
    httpTaskGet
        { url = "/_x/read/" ++ unpackFilePath path
        , resolver = textResolver
        }
        |> Task.andThen
            (\contents ->
                case
                    contents
                        |> Elm.Parser.parseToFile
                        |> Result.mapError ToString.deadEndsToStrings
                        |> Result.mapError (String.join "\n")
                        |> Result.mapError Http.BadBody
                of
                    Ok value ->
                        Task.succeed value

                    Err err ->
                        Task.fail err
            )
        |> Task.attempt (command path)



-- VIEW


view : Model -> Browser.Document FrontendMsg
view model =
    { title = ""
    , body =
        [ Element.layout []
            (Element.column
                -- left could be 185
                [ Element.alignLeft, Element.paddingEach { top = 40, left = 40, right = 40, bottom = 0 } ]
                (Element.el
                    [ Element.centerX

                    --, Font.typeface "IBM Plex Sans"
                    , Font.family
                        [ Font.typeface "Quicksand"
                        , Font.sansSerif
                        ]

                    --, Font.typeface [ "IBM Plex Sans", "sans-serif" ]
                    --, Font.family
                    --    [ Font.external
                    --        { name = "IBM Plex Sans"
                    --        , url = "https://fonts.googleapis.com/css2?family=IBM+Plex+Sans:ital,wght@0,100..700;1,100..700&display=swap"
                    --        }
                    --    , Font.sansSerif
                    --    ]
                    , Font.size 72
                    , Font.color (Element.rgb255 120 120 120)
                    , Element.paddingEach { defaultPadding | bottom = 20 }
                    ]
                    (Element.text "elm-clerk")
                    :: viewErrors model.errors
                    ++ (Element.column [ Element.spacing 4 ] (model.fileList |> List.map viewFileListItem)
                            |> Element.el [ Element.paddingXY 0 4 ]
                            |> List.singleton
                       )
                    --++ (model.source
                    --        |> Maybe.map List.singleton
                    --        |> Maybe.withDefault []
                    --        |> List.map (\source -> viewCode (Code (getHostText source model.functions model.constants)))
                    --   )
                    ++ (case ( model.sourceFile, model.currentFileName, model.errors ) of
                            ( Just _, _, _ ) ->
                                model.sections
                                    |> List.map
                                        (viewSection
                                            model.outputs
                                            model.selections
                                            model.interactives
                                        )

                            ( _, Nothing, _ ) ->
                                [ Element.el
                                    [ Font.family
                                        [ Font.typeface "Quicksand"
                                        , Font.sansSerif
                                        ]
                                    ]
                                    (Element.text
                                        (if List.length model.fileList >= 0 then
                                            "No file selected"

                                         else
                                            "No .elm files in the pages folder. Create one!"
                                        )
                                    )
                                ]

                            ( _, _, [] ) ->
                                [ Element.el
                                    [ Font.family
                                        [ Font.typeface "Quicksand"
                                        , Font.sansSerif
                                        ]
                                    ]
                                    (Element.text "Loading...")
                                ]

                            _ ->
                                []
                       )
                )
            )
        ]
    }


viewFileListItem : FileName -> Element FrontendMsg
viewFileListItem (FileName listItem) =
    Element.Input.button []
        { onPress = Just (Open1FileName (FileName listItem))
        , label = Element.text listItem
        }



--viewSettings : Bool -> List (Element FrontendMsg)
--viewSettings runOnHost =
--    Element.Input.checkbox []
--        { label = Element.Input.labelRight [] (Element.text "Run on host")
--        , checked = runOnHost
--        , onChange = RunOnHostChanged
--        , icon = Element.Input.defaultCheckbox
--        }
--        |> Element.el [ Element.Border.solid, Element.Border.width 1, Element.padding 9 ]
--        |> Element.el [ Element.paddingXY 0 4 ]
--        |> List.singleton
--= Label LabelLocation (List (Attribute msg)) (Element msg)
--{ onChange : Bool -> msg
--, icon : Bool -> Element msg
--, checked : Bool
--, label : Label msg


viewSection : IdDict FunctionName Output -> Selections -> Interactives -> Section -> Element FrontendMsg
viewSection outputs selections interactives section =
    let
        transform : Result OutputError OutputValue -> Result OutputError OutputValue
        transform valueResult =
            case valueResult of
                Err _ ->
                    valueResult

                Ok (OutputHtml _) ->
                    valueResult

                Ok (OutputValue value) ->
                    Ok (OutputValue value)
    in
    Element.column [ width fill, paddingEach { top = 10, right = 0, bottom = 0, left = 0 } ]
        (case section of
            MarkdownSection markdown ->
                [ viewMarkdownHtml markdown ]

            CodeSection code ->
                [ viewCode code ]

            EvaluatedSection code output ->
                [ viewCode code
                , case transform output of
                    Ok value ->
                        viewOutputValue value

                    Err value ->
                        viewOutputError value
                ]

            InteractiveSection code functionName ->
                [ viewCode code ]
                    ++ (case Maybe.map2 Tuple.pair (IdDict.get functionName outputs) (IdDict.get functionName selections) of
                            Nothing ->
                                if IdDict.member functionName outputs then
                                    [ viewOutputError (OutputError "Function not in selectors") ]

                                else if IdDict.member functionName selections then
                                    [ viewOutputError (OutputError "Function not in outputs") ]

                                else
                                    [ viewOutputError (OutputError "Function not in selectors nor outputs") ]

                            Just ( output, selectionResult ) ->
                                case selectionResult of
                                    Err errors ->
                                        errors
                                            |> String.join "\n"
                                            |> OutputError
                                            |> viewOutputError
                                            |> List.singleton

                                    Ok selection ->
                                        [ Element.row
                                            [ width fill
                                            , Element.Background.color (Element.rgb255 240 240 240)
                                            , Element.paddingXY (graySidePadding - 9) 0
                                            ]
                                            (selection.parameters
                                                |> List.map
                                                    (\parameter -> viewInteractive interactives functionName ( parameter.parameterName, parameter.typeName ))
                                            )
                                        , case transform output of
                                            Ok value ->
                                                viewOutputValue value

                                            Err value ->
                                                viewOutputError value
                                        ]
                       )

            ErrorSection error ->
                List.map viewOutputError error
        )


viewInteractive : Interactives -> FunctionName -> ( ParameterName, TypeName ) -> Element FrontendMsg
viewInteractive interactives functionName ( (ParameterName bindingString) as binding, (TypeName typeNameString) as typeName ) =
    let
        maybeValue : Maybe RawInteractiveValue
        maybeValue =
            Interactives.get ( functionName, binding ) interactives
    in
    case IdDict.get typeName Boundary.typeNodeMap of
        Nothing ->
            viewOutputError (OutputError (bindingString ++ " - Interactive input of \"" ++ typeNameString ++ "\" not supported"))

        Just interactiveElement ->
            Element.Lazy.lazy3 interactiveElement.element functionName binding maybeValue


viewMarkdownHtml : Markdown -> Element FrontendMsg
viewMarkdownHtml =
    Element.Lazy.lazy
        (\markdown ->
            let
                markdownView : Markdown -> Result String (List (Html.Html msg))
                markdownView (Markdown localMarkdown) =
                    localMarkdown
                        |> Markdown.Parser.parse
                        |> Result.mapError (\error -> error |> List.map Markdown.Parser.deadEndToString |> String.join "\n")
                        |> Result.andThen (Markdown.Renderer.render Markdown.Renderer.defaultHtmlRenderer)
            in
            case markdownView markdown of
                Ok values ->
                    values
                        |> Html.div []
                        |> Element.html
                        |> Element.el
                            [ width maxWidth
                            , Font.family
                                [ Font.typeface "Fira Sans"
                                , Font.sansSerif
                                ]
                            ]

                Err err ->
                    Element.text err
        )


viewMarkdown : Markdown -> Element FrontendMsg
viewMarkdown markdown =
    let
        markdownView : Markdown -> Result String (List (Element msg))
        markdownView (Markdown localMarkdown) =
            localMarkdown
                |> Markdown.Parser.parse
                |> Result.mapError (\error -> error |> List.map Markdown.Parser.deadEndToString |> String.join "\n")
                |> Result.andThen (Markdown.Renderer.render Markdown.Renderer.ElmUi.renderer)
    in
    case markdownView markdown of
        Ok values ->
            values
                |> Element.column []

        Err err ->
            Element.text err


viewChart : Element msg
viewChart =
    Element.el [ width maxWidth, Element.paddingEach { top = 40, left = 40, right = 40, bottom = 0 } ] <|
        Element.html <|
            C.chart
                [ CA.height 200
                , CA.width 300
                , CA.padding { top = 10, bottom = 5, left = 10, right = 10 }
                ]
                [ C.xLabels []
                , C.yLabels [ CA.withGrid ]
                , C.series .x
                    [ C.interpolated .y [ CA.monotone ] [ CA.circle ]
                    , C.interpolated .z [ CA.monotone ] [ CA.square ]
                    ]
                    [ { x = 1, y = 2, z = 3 }
                    , { x = 5, y = 4, z = 1 }
                    , { x = 10, y = 2, z = 4 }
                    ]
                ]


viewCode : Code -> Element msg
viewCode =
    Element.Lazy.lazy
        (\(Code code) ->
            Element.el [ width maxWidth ] <|
                Source.viewExpression [ scrollbarX, monospace ]
                    { highlight = Nothing
                    , buttons = []
                    , source = code
                    }
        )


viewErrors : List String -> List (Element FrontendMsg)
viewErrors errors =
    errors |> List.map OutputError |> List.map viewOutputError


viewOutputValue : OutputValue -> Element FrontendMsg
viewOutputValue =
    Element.Lazy.lazy
        (\outputValue ->
            let
                viewHtml : Html.Html FrontendMsg -> Element FrontendMsg
                viewHtml html =
                    html
                        |> Element.html
                        |> Element.el [ Element.paddingEach { top = 12, right = graySidePadding, bottom = 4, left = graySidePadding } ]
            in
            case outputValue of
                OutputHtml html ->
                    viewHtml html

                OutputValue value ->
                    case Kernel.html.fromValue value of
                        Just html ->
                            html
                                |> Kernel.Html.htmlToReal
                                |> viewHtml

                        _ ->
                            viewOutput ("-> " ++ Value.toString value)
        )


viewOutputError : OutputError -> Element FrontendMsg
viewOutputError =
    Element.Lazy.lazy
        (\output ->
            case output of
                OutputError error ->
                    viewOutput error

                OutputEmpty ->
                    Element.none
        )


viewOutput : String -> Element msg
viewOutput output =
    Element.el [ Element.paddingXY 0 3, width fill ] <|
        Element.el
            [ width <| maxWidth
            , height <| fill
            , Element.Background.color (Element.rgb255 240 240 240)
            , Element.paddingXY graySidePadding 8
            ]
        <|
            el
                [ width shrink
                , height <| maximum 300 shrink
                , scrollbarY
                , clipX
                , Element.htmlAttribute (Html.Attributes.style "word-break" "break-word")
                ]
                (paragraph [ monospace, Font.size 20 ] [ text output ])


defaultPadding : { top : Int, right : Int, bottom : Int, left : Int }
defaultPadding =
    { top = 0, right = 0, bottom = 0, left = 0 }


maxWidth : Element.Length
maxWidth =
    maximum 1000 fill


graySidePadding : Int
graySidePadding =
    14


monospace : Attribute msg
monospace =
    Font.family
        [ Font.typeface "Fira Code"
        , Font.monospace
        ]



-- Don't include DefaultViewers.elm. And none of the pages.


projectSourceFileNames : List String
projectSourceFileNames =
    []



--[ "src/Backend.elm"
--, "src/Boundary.elm"
--, "src/ClerkFile.elm"
--, "src/Common.elm"
--, "src/Frontend.elm"
--, "src/GetHostText.elm"
--, "src/HostFunctions.elm"
--, "src/HostReference.elm"
--, "src/IdDict.elm"
--, "src/Interactives.elm"
--, "src/SectionsHost.elm"
--, "src/SectionsInterpreter.elm"
--, "src/Selection.elm"
--, "src/TestHost.elm"
--, "src/ToString.elm"
--, "src/Types.elm"
--, "src/Utilities.elm"
--, "vendor/elm-interpreter/src/Environment.elm"
--, "vendor/elm-interpreter/src/Eval.elm"
--, "vendor/elm-interpreter/src/EvalResult.elm"
--, "vendor/elm-interpreter/src/InterpreterTypes.elm"
--, "vendor/elm-interpreter/src/Kernel.elm"
--, "vendor/elm-interpreter/src/Syntax.elm"
--, "vendor/elm-interpreter/src/TopologicalSort.elm"
--, "vendor/elm-interpreter/src/UI.elm"
--, "vendor/elm-interpreter/src/Value.elm"
--, "vendor/elm-interpreter/src/Eval/Expression.elm"
--, "vendor/elm-interpreter/src/Eval/Module.elm"
--, "vendor/elm-interpreter/src/Eval/Types.elm"
--, "vendor/elm-interpreter/src/Expression/Extra.elm"
--, "vendor/elm-interpreter/src/Kernel/Debug.elm"
--, "vendor/elm-interpreter/src/Kernel/Html.elm"
--, "vendor/elm-interpreter/src/Kernel/JsArray.elm"
--, "vendor/elm-interpreter/src/Kernel/String.elm"
--, "vendor/elm-interpreter/src/Kernel/Utils.elm"
--, "vendor/elm-interpreter/src/List/MyExtra.elm"
--, "vendor/elm-interpreter/src/UI/Source.elm"
--, "vendor/elm-interpreter/src/UI/Theme.elm"
--]
