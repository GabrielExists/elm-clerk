module Frontend exposing (Model, app)

import Boundary
import Browser exposing (UrlRequest(..))
import Browser.Dom
import Browser.Navigation as Nav
import Chart as C
import Chart.Attributes as CA
import ClerkFile exposing (parseFile)
import Cmd.Extra exposing (add, pure, with)
import Common exposing (notifyIn)
import Element exposing (Attribute, Element, clipX, el, fill, height, maximum, paddingEach, paragraph, scrollbarX, scrollbarY, shrink, text, width)
import Element.Background
import Element.Font as Font
import Element.Input
import Element.Lazy
import Elm.Docs
import Elm.Package
import Elm.Project exposing (Project(..))
import Elm.Syntax.Node exposing (Node(..))
import Elm.TypeInference
import Elm.Version
import FastDict as Dict exposing (Dict)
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
import Result.MyExtra
import SectionsHost exposing (generateOutputHost)
import SectionsInterpreter exposing (makeInputCommentSection)
import Selection
import Task exposing (Task)
import ToString exposing (errorToString, httpErrorToString, unpackChecksum, unpackFunctionName)
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyBundle, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSection(..), InputSections, InteractiveElement, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), RawInteractiveValue(..), Section(..), Selection, Selections, ToBackend(..), ToFrontend(..), TypeName(..), Viewer)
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
      , error = ""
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
                                |> handleTextError model

                Err error ->
                    handleHtmlError model error "Open4FetchedFile"

        Startup4FetchedElmJson result ->
            case result of
                Ok project ->
                    case project of
                        Elm.Project.Application { elm, dirs, depsDirect, depsIndirect, testDepsDirect, testDepsIndirect } ->
                            let
                                --makeUrl : ( Elm.Package.Name, Elm.Version.Version ) -> String
                                --makeUrl ( name, version ) =
                                --    "https://package.elm-lang.org/packages/"
                                --        ++ Elm.Package.toString name
                                --        ++ "/"
                                --        ++ Elm.Version.toString version
                                --        ++ "/docs.json"
                                makeUrl : ( ( Elm.Package.Name, Elm.Version.Version ), String ) -> String
                                makeUrl ( ( name, version ), fileName ) =
                                    "/_x/read/elm-stuff/libraries/"
                                        ++ Elm.Package.toString name
                                        ++ "/"
                                        ++ Elm.Version.toString version
                                        ++ "/"
                                        ++ fileName

                                --"docs.json"
                                makeRequest : DependencyName -> ( String, Task Http.Error DependencyBundle )
                                makeRequest name =
                                    ( dependencyNameToString name
                                    , Task.map2 (\a b -> { name = name, project = a, docs = b })
                                        (httpTaskGet
                                            { url = makeUrl ( name, "elm.json" )
                                            , resolver = jsonResolver Elm.Project.decoder
                                            }
                                        )
                                        (httpTaskGet
                                            { url = makeUrl ( name, "docs.json" )
                                            , resolver = jsonResolver (Json.Decode.list Elm.Docs.decoder)
                                            }
                                        )
                                    )
                            in
                            List.concat [ depsDirect, depsIndirect ]
                                |> List.map makeRequest
                                |> List.MyExtra.deduplicateByKey Tuple.first
                                |> (\requests ->
                                        ( { model | dependencies = [], depTotalDependencies = List.length requests }
                                        , List.map Tuple.second requests |> List.map (\task -> task |> Task.attempt Startup5FetchedDependency) |> Cmd.batch
                                        )
                                   )

                        Elm.Project.Package _ ->
                            ( { model
                                | error = "Found an elm.json that was a package, expected this project to be an application"
                              }
                            , Cmd.none
                            )

                Err error ->
                    handleHtmlError model error "Open8FetchedElmJson"

        Startup5FetchedDependency result ->
            case result of
                Ok dependency ->
                    let
                        newDependencies : List DependencyBundle
                        newDependencies =
                            dependency :: model.dependencies

                        pair : ( Model, Cmd msg )
                        pair =
                            pure { model | dependencies = newDependencies }
                    in
                    if List.length newDependencies == model.depTotalDependencies then
                        pair
                            |> add
                                (Http.get
                                    { url = "/_x/read/src/DefaultViewers.elm"
                                    , expect = Http.expectString Startup6FetchedDefaults
                                    }
                                )

                    else
                        pair

                Err error ->
                    { model
                        | error =
                            "Failed reading dependencies: "
                                ++ httpErrorToString error
                                ++ "\nHave you run prepare.py to put your dependencies in the elm-stuff folder?"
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
                                |> add (notifyIn Open3CreateSelections 20)

                        Err deadEnds ->
                            deadEnds
                                |> ToString.deadEndsToStrings
                                |> String.join "\n"
                                |> handleTextError model

                Err error ->
                    handleHtmlError model error "Startup6FetchedDefaults"

        Open1FileName fileName ->
            ( { model
                | currentFileName = Just fileName
                , outputs = IdDict.clear model.outputs
              }
            , Cmd.batch [ requestPage fileName, sendToBackend (FilenameToBackend fileName) ]
            )

        Open2FetchedFile result ->
            case result of
                Ok source ->
                    let
                        checksum =
                            makeChecksum (FullCode source)
                    in
                    if checksum |> Just |> checksumEqual model.sourceChecksum |> not then
                        case parseFile (FullCode source) of
                            Ok sourceFile ->
                                ( { model
                                    | sourceFile = sourceFile |> Just
                                    , sourceChecksum = Just checksum
                                  }
                                , Cmd.batch
                                    [ notifyIn Open3CreateSelections 20
                                    ]
                                )

                            Err deadEnds ->
                                deadEnds
                                    |> ToString.deadEndsToStrings
                                    |> String.join "\n"
                                    |> handleTextError model

                    else
                        pure model

                Err error ->
                    handleHtmlError model error "Open2FetchedFile"

        Open3CreateSelections ->
            case model.defaultViewersFile of
                Nothing ->
                    ( model, notifyIn Open3CreateSelections 500 )

                Just defaultViewersFile ->
                    case model.sourceFile of
                        Just sourceFile ->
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
                                    maybeProject [ sourceFile, defaultViewersFile ] dependencies
                            in
                            case projectResult of
                                Ok project ->
                                    let
                                        pair =
                                            pure
                                                { model
                                                    | depInferenceProject = Just project
                                                }
                                    in
                                    case model.currentFileName of
                                        Just _ ->
                                            pair
                                                |> add (notifyIn Open4AttemptCalculation 10)

                                        Nothing ->
                                            pair

                                Err error ->
                                    handleError model error

                        _ ->
                            { model | error = "Requested new source when there was no source yet" } |> pure

        Open4AttemptCalculation ->
            case ( ( model.sourceFile, model.sourceChecksum ), model.defaultViewersFile, model.depInferenceProject ) of
                ( ( Just sourceFile, Just sourceChecksum ), Just defaultViewersFile, Just project ) ->
                    let
                        maybeSelections =
                            Selection.makeDeclarationSelections sourceFile defaultViewersFile project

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
                            getHostText sourceChecksum maybeSelections
                    in
                    if unpackChecksum newFunctionListChecksum == Host.functionListChecksum then
                        pure newModel

                    else
                        ( newModel
                        , Http.post
                            { url = "/_x/write/src/Host.elm"
                            , body = Http.stringBody "application/text" hostContents
                            , expect = Http.expectWhatever Open5WroteHost
                            }
                        )

                --( SectionsInterpreter.evaluateFullSource sourceFile defaultViewersFile project model
                _ ->
                    handleTextError model "Missing source or default viewers file or source checksum or inference project at calculation. They should always be filled at this point."

        Open5WroteHost _ ->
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
                    handleHtmlError model error "GotList"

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
                , notifyIn (ReloadFunction functionName requestIndex) 400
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
                                , expect = Http.expectString Open2FetchedFile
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

        Startup2StoredToFrontend { interactives, scroll, fileName, runOnHost } ->
            ( { model
                | interactives = interactives
                , currentFileName = fileName
              }
            , Cmd.batch
                [ Task.perform (\_ -> NoOp) (Browser.Dom.setViewport 0 scroll)
                , case fileName of
                    Just (FileName currentFileName) ->
                        Http.get
                            { url = "/_x/read/pages/" ++ currentFileName
                            , expect = Http.expectString Startup3FetchedFile
                            }

                    Nothing ->
                        Cmd.none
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
requestPage (FileName fileName) =
    Http.get
        { url = "/_x/read/pages/" ++ fileName
        , expect = Http.expectString Open2FetchedFile
        }


handleHtmlError : FrontendModel -> Http.Error -> String -> ( FrontendModel, Cmd msg )
handleHtmlError model error comment =
    ( { model
        | error =
            comment
                ++ ": "
                ++ httpErrorToString error
      }
    , Cmd.none
    )


handleTextError : FrontendModel -> String -> ( FrontendModel, Cmd msg )
handleTextError model text =
    ( { model
        | error =
            text
      }
    , Cmd.none
    )


handleError : FrontendModel -> Error -> ( FrontendModel, Cmd msg )
handleError model error =
    ( { model
        | error = errorToString error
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
                    :: viewError model.error
                    ++ (Element.column [ Element.spacing 4 ] (model.fileList |> List.map viewFileListItem)
                            |> Element.el [ Element.paddingXY 0 4 ]
                            |> List.singleton
                       )
                    --++ (model.source
                    --        |> Maybe.map List.singleton
                    --        |> Maybe.withDefault []
                    --        |> List.map (\source -> viewCode (Code (getHostText source model.functions model.constants)))
                    --   )
                    ++ (case ( model.sourceFile, model.currentFileName, model.error ) of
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

                            ( _, _, "" ) ->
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


viewError : String -> List (Element FrontendMsg)
viewError error =
    case error of
        "" ->
            []

        _ ->
            String.split "\n" error |> List.map OutputError |> List.map viewOutputError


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
