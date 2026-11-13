module Frontend exposing (Model, app)

import Boundary exposing (declarationTypeAnnotation)
import Browser exposing (UrlRequest(..))
import Browser.Dom
import Browser.Navigation as Nav
import Chart as C
import Chart.Attributes as CA
import Cmd.Extra exposing (add, pure, with)
import Common exposing (notifyIn)
import Element exposing (Attribute, Element, clipX, el, fill, height, maximum, paddingEach, paragraph, scrollbarX, scrollbarY, shrink, text, width)
import Element.Background
import Element.Border
import Element.Font as Font
import Element.Input
import Element.Lazy
import Elm
import Elm.Docs
import Elm.Package
import Elm.Parser.Comments as Comments
import Elm.Parser.Declarations
import Elm.Parser.Imports exposing (importDefinition)
import Elm.Parser.Layout as Layout
import Elm.Parser.Modules exposing (moduleDefinition)
import Elm.Project exposing (Project(..))
import Elm.Syntax.Declaration exposing (Declaration(..))
import Elm.Syntax.Expression exposing (Expression)
import Elm.Syntax.File exposing (File)
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.Syntax.Pattern exposing (Pattern)
import Elm.Syntax.Range exposing (Range)
import Elm.Syntax.TypeAnnotation exposing (TypeAnnotation)
import Elm.TypeInference
import Elm.Version
import Eval.Expression
import Eval.Module
import FastDict as Dict exposing (Dict)
import GetHostText exposing (dependencyNameToString, getHostText, makeFile, maybeProject)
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
import List.Extra exposing (Step(..))
import List.MyExtra
import Markdown.Parser
import Markdown.Renderer
import Markdown.Renderer.ElmUi
import Maybe.Extra
import Parser exposing (DeadEnd)
import ParserFast
import ParserWithComments exposing (WithComments)
import Regex
import Result.Extra
import Selection exposing (makeDeclarationSelection)
import SynRope as Rope exposing (Rope)
import Task exposing (Task)
import ToString exposing (errorToString, evalErrorDataToString, httpErrorToString)
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyBundle, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSection(..), InputSections, InteractiveElement, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), RawInteractiveValue(..), Section(..), ToBackend(..), ToFrontend(..), TypeName(..), Viewer)
import UI.Source as Source
import Url
import Utilities exposing (extractNameFromDeclaration, extractPatternFromDeclaration)
import Value


overrideAlwaysHost : Bool
overrideAlwaysHost =
    True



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
      , source = Nothing
      , defaultViewers = Nothing
      , checksum = Nothing
      , error = ""
      , fileList = []
      , sections = []
      , interactives = Interactives.empty
      , functions = IdDict.empty (\(FunctionName functionName) -> functionName)
      , constants = IdDict.empty (\(FunctionName functionName) -> functionName)
      , outputs = IdDict.empty (\(FunctionName functionName) -> functionName)
      , reloadRequests = IdDict.empty (\(FunctionName functionName) -> functionName)
      , runOnHost = True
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
                    pure
                        { model
                            | source = source |> FullCode |> Just
                        }
                        |> add (notifyIn CheckGenerateOutputs 100)
                        |> add
                            (Http.get { url = "/_x/read/elm.json", expect = Http.expectJson Startup4FetchedElmJson Elm.Project.decoder })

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
                Ok defaultViewersText ->
                    case model.source of
                        Just source ->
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
                                    maybeProject [ source, FullCode defaultViewersText ] dependencies
                            in
                            case projectResult of
                                Ok project ->
                                    let
                                        pair =
                                            pure
                                                { model
                                                    | depInferenceProject = Just project
                                                    , defaultViewers = FullCode defaultViewersText |> Just
                                                }
                                    in
                                    case model.currentFileName of
                                        Just fileName ->
                                            pair
                                                |> add (notifyIn (Open1FileName fileName) 10)

                                        Nothing ->
                                            pair

                                Err error ->
                                    handleError model error

                        Nothing ->
                            { model | error = "Requested new source when there was no source yet" } |> pure

                Err error ->
                    handleHtmlError model error "Open10FetchedDefaults"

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
                    if makeChecksum (FullCode source) |> Just |> checksumEqual Nothing |> not then
                        ( { model | source = source |> FullCode |> Just }
                        , Cmd.batch
                            [ notifyIn CheckGenerateOutputs 100
                            , notifyIn Open3AttemptCalculation 200
                            ]
                        )

                    else
                        pure model

                Err error ->
                    handleHtmlError model error "Open4FetchedFile"

        Open3AttemptCalculation ->
            case model.depInferenceProject of
                Nothing ->
                    ( model, notifyIn Open3AttemptCalculation 500 )

                Just project ->
                    case ( model.source, model.defaultViewers ) of
                        ( Just source, Just defaultViewers ) ->
                            ( evaluateFullSource source defaultViewers project model
                            , Http.post
                                { url = "/_x/write/src/Host.elm"
                                , body = Http.stringBody "application/text" (getHostText source defaultViewers project)
                                , expect = Http.expectWhatever Open4WroteHost
                                }
                            )

                        _ ->
                            handleTextError model "Missing source or default viewers at calculation. They should always be filled at this point."

        Open4WroteHost _ ->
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

        CheckGenerateOutputs ->
            case ( IdDict.isEmpty model.functions, Maybe.Extra.isJust model.source, IdDict.isEmpty model.outputs ) of
                ( False, True, True ) ->
                    let
                        newOutputs =
                            IdDict.map
                                (\_ { function, declaration } ->
                                    applyPartiallyApplied model.interactives function declaration
                                )
                                model.functions
                    in
                    ( { model | outputs = newOutputs }, Cmd.none )

                _ ->
                    pure model

        ReloadFunction functionName requestIndex ->
            if requestIndex == (IdDict.get functionName model.reloadRequests |> Maybe.withDefault 0) then
                let
                    newOutput : Result OutputError OutputValue
                    newOutput =
                        calculateOutput
                            (if overrideAlwaysHost then
                                True

                             else
                                model.runOnHost
                            )
                            model.interactives
                            model.functions
                            functionName
                in
                ( { model | outputs = IdDict.insert functionName newOutput model.outputs }, Cmd.none )

            else
                pure model

        RunOnHostChanged runOnHost ->
            ( { model | runOnHost = runOnHost }, sendToBackend (NewRunOnHostToBackend runOnHost) )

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
                , runOnHost = runOnHost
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
                        notifyIn CheckGenerateOutputs 100
                ]
            )


makeChecksum : FullCode -> Checksum
makeChecksum (FullCode source) =
    source |> Hash.fromString |> Hash.toString |> Checksum


checksumEqual : Maybe Checksum -> Maybe Checksum -> Bool
checksumEqual first second =
    case ( first, second ) of
        ( Just (Checksum firstText), Just (Checksum secondText) ) ->
            firstText == secondText

        _ ->
            False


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



-- PARSING TEXT INPUT


extractFromRange : Range -> String -> Code
extractFromRange range source =
    "TODO IMPLEMENT SOURCE EXTRACTION"
        |> Code


parseSections : FullCode -> Result (List DeadEnd) (List InputSection)
parseSections (FullCode fullSource) =
    let
        normalizedSource =
            fullSource
                |> String.replace "\u{000D}\n" "\n"

        newSectionRegex : Regex.Regex
        newSectionRegex =
            Maybe.withDefault Regex.never <|
                Regex.fromString "\n\n+(?=[^\\s])"

        fileDeclarations : ParserFast.Parser (List InputSection)
        fileDeclarations =
            ParserFast.loopWhileSucceeds
                (Layout.moduleLevelIndentationFollowedBy
                    (ParserFast.map2
                        (\declarationParsed commentsAfter ->
                            commentsToSections declarationParsed.comments
                                ++ [ DeclarationInputSection (extractFromRange (declarationParsed.syntax |> Node.range) normalizedSource) declarationParsed.syntax ]
                                ++ commentsToSections commentsAfter
                        )
                        Elm.Parser.Declarations.declaration
                        Layout.optimisticLayout
                    )
                )
                []
                (\newSections sections -> sections ++ newSections)
                identity

        commentsToSections : Rope (Node String) -> List InputSection
        commentsToSections comments =
            comments |> Rope.toList |> List.map (Node.map Markdown) |> List.map CommentInputSection

        file : ParserFast.Parser ClerkFile
        file =
            ParserFast.map4
                (\moduleDefinition moduleComments imports declarations ->
                    { moduleDefinition = moduleDefinition.syntax
                    , imports = imports.syntax
                    , sections =
                        commentsToSections moduleDefinition.comments
                            ++ commentsToSections moduleComments
                            ++ commentsToSections imports.comments
                            ++ declarations
                    }
                )
                (Layout.layoutStrictFollowedByWithComments
                    moduleDefinition
                )
                (Layout.layoutStrictFollowedByComments
                    (ParserFast.map2OrSucceed
                        (\moduleDocumentation commentsAfter ->
                            Rope.one moduleDocumentation |> Rope.filledPrependTo commentsAfter
                        )
                        Comments.moduleDocumentation
                        Layout.layoutStrict
                        Rope.empty
                    )
                )
                (ParserWithComments.many importDefinition)
                fileDeclarations

        parser : ParserFast.Parser (List InputSection)
        parser =
            ParserFast.skipWhileWhitespaceFollowedBy
                (ParserFast.loopWhileSucceeds
                    (ParserFast.oneOf2
                        (ParserFast.map (\x -> DeclarationInputSection (Code "") x.syntax) Elm.Parser.Declarations.declaration)
                        (ParserFast.map (\x -> x |> Node.map Markdown |> CommentInputSection) Comments.singleLineComment)
                        |> ParserFast.followedBySkipWhileWhitespace
                    )
                    []
                    (\cell list -> cell :: list)
                    (\list -> List.reverse list)
                )
    in
    normalizedSource
        |> ParserFast.run file
        |> Result.map .sections



-- SECTIONS EVALUATION


evaluateFullSource : FullCode -> FullCode -> Elm.TypeInference.Project -> Model -> Model
evaluateFullSource source defaultViewers project model =
    let
        maybeFile : Result Error File
        maybeFile =
            makeFile source

        maybeEnv : Result Error Env
        maybeEnv =
            maybeFile
                |> Result.andThen Eval.Module.buildInitialEnv

        ( sections, ( functions, constants ) ) =
            evaluateSections
                (if overrideAlwaysHost then
                    True

                 else
                    model.runOnHost
                )
                source
                defaultViewers
                project
                maybeEnv
    in
    { model
        | source = Just source
        , functions = functions
        , constants = constants
        , sections = sections
    }


evaluateSections : Bool -> FullCode -> FullCode -> Elm.TypeInference.Project -> Result Error Env -> ( List Section, ( IdDict FunctionName Types.Function, IdDict FunctionName Types.Constant ) )
evaluateSections runOnHost source defaultViewers project maybeEnv =
    let
        viewersResult : Result Error ( IdDict TypeName Elm.Expression, List String )
        viewersResult =
            Selection.makeAllViewersAndName source defaultViewers project

        sectionsResult : Result (List DeadEnd) (List InputSection)
        sectionsResult =
            Debug.log "parseSections source" (parseSections source)

        ( evaluatedSections, functions, constants ) =
            case ( viewersResult, sectionsResult ) of
                ( Ok ( viewers, userFileName ), Ok sections ) ->
                    sections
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

                ( _, Err deadEnds ) ->
                    ( [ ErrorSection (ToString.deadEndsToStrings deadEnds |> List.map OutputError) ]
                    , IdDict.empty (\(FunctionName functionName) -> functionName)
                    , IdDict.empty (\(FunctionName functionName) -> functionName)
                    )

                ( Err error, _ ) ->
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

        CommentInputSection (Node _ (Markdown text)) ->
            ( (let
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
            , Nothing
            , Nothing
            )


makeConstant functionName declaration =
    Boundary.declarationTypeAnnotation declaration
        |> Result.map Boundary.bigAnnotationToList
        |> Result.andThen Boundary.parseReturnType
        |> Result.toMaybe
        |> Maybe.map (\typeName -> ( functionName, Types.Constant typeName ))



-- EVALUATION


hostFunctionList : Dict String (List Value -> Output)
hostFunctionList =
    Host.functionList
        |> Dict.fromList


calculateOutput : Bool -> Interactives -> IdDict FunctionName Function -> FunctionName -> Output
calculateOutput runOnHost interactives functions ((FunctionName functionNameString) as functionName) =
    case IdDict.get functionName functions of
        Just { function, declaration } ->
            if not runOnHost then
                applyPartiallyApplied interactives function declaration

            else
                case Dict.get functionNameString hostFunctionList of
                    Just hostFunction ->
                        applyPartiallyAppliedHost interactives function hostFunction functionName declaration

                    Nothing ->
                        OutputError "Couldn't load function on host" |> Err

        Nothing ->
            OutputError "No function stored with this name! This is an internal error." |> Err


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
                    ++ (if overrideAlwaysHost then
                            []

                        else
                            viewSettings model.runOnHost
                       )
                    --++ (model.source
                    --        |> Maybe.map List.singleton
                    --        |> Maybe.withDefault []
                    --        |> List.map (\source -> viewCode (Code (getHostText source model.functions model.constants)))
                    --   )
                    ++ (case ( model.source, model.currentFileName, model.error ) of
                            ( Just _, _, _ ) ->
                                model.sections
                                    |> List.map
                                        (viewSection
                                            model.outputs
                                            model.functions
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


viewSettings : Bool -> List (Element FrontendMsg)
viewSettings runOnHost =
    Element.Input.checkbox []
        { label = Element.Input.labelRight [] (Element.text "Run on host")
        , checked = runOnHost
        , onChange = RunOnHostChanged
        , icon = Element.Input.defaultCheckbox
        }
        |> Element.el [ Element.Border.solid, Element.Border.width 1, Element.padding 9 ]
        |> Element.el [ Element.paddingXY 0 4 ]
        |> List.singleton



--= Label LabelLocation (List (Attribute msg)) (Element msg)
--{ onChange : Bool -> msg
--, icon : Bool -> Element msg
--, checked : Bool
--, label : Label msg


viewSection : IdDict FunctionName Output -> IdDict FunctionName Function -> Interactives -> Section -> Element FrontendMsg
viewSection outputs functions interactives section =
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
                    ++ (case Maybe.map2 Tuple.pair (IdDict.get functionName outputs) (IdDict.get functionName functions) of
                            Nothing ->
                                [ viewOutputError (OutputError "Evaluating...") ]

                            Just ( output, function ) ->
                                [ Element.row
                                    [ width fill
                                    , Element.Background.color (Element.rgb255 240 240 240)
                                    , Element.paddingXY (graySidePadding - 9) 0
                                    ]
                                    (List.map
                                        (viewInteractive interactives functionName)
                                        function.pairs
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
        (\(OutputError output) ->
            viewOutput output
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
