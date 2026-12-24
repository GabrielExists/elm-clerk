module Types exposing (..)

import Browser exposing (UrlRequest)
import Browser.Navigation exposing (Key)
import Element exposing (Element)
import Elm
import Elm.CodeGen
import Elm.Dependency
import Elm.Docs
import Elm.Package
import Elm.Project
import Elm.Syntax.Declaration exposing (Declaration)
import Elm.Syntax.File exposing (File)
import Elm.Syntax.Import exposing (Import)
import Elm.Syntax.Module exposing (Module)
import Elm.Syntax.Node exposing (Node)
import Elm.TypeInference
import Elm.TypeInference.Type
import Elm.Version
import FastDict as Dict exposing (Dict)
import FastSet exposing (Set)
import Html exposing (Html)
import Http
import InterpreterTypes exposing (PartiallyAppliedFunction, Value)
import Lamdera exposing (ClientId)
import Parser exposing (DeadEnd)
import Task exposing (Task)
import Url exposing (Url)


type alias FrontendModel =
    { key : Key
    , currentFileName : Maybe FileName
    , sourceFile : Maybe ClerkFile
    , sourceChecksum : Maybe Checksum
    , defaultViewersFile : Maybe ClerkFile
    , errors : List String
    , fileList : List FileName
    , sections : List Section
    , interactives : Interactives
    , selections : Selections
    , reloadRequests : IdDict FunctionName Int
    , interpreterFunctions : IdDict FunctionName Function
    , outputs : IdDict FunctionName Output
    , depMainProject : Maybe Elm.Project.ApplicationInfo
    , dependencies : List DependencyBundle
    , depTotalDependencies : Int
    , depProjectSources : List File
    , depTotalProjectSources : Int
    , depInferenceProject : Maybe Elm.TypeInference.Project
    , depDisambiguatingRequested : Set String
    , depDisambiguatingFiles : List ( PackageName, File )
    , depTotalDisambiguating : Int
    }


type alias PackageName =
    Elm.TypeInference.Type.PackageName


type Constant
    = Constant TypeName


type alias BackendModel =
    { message : String
    , interactives : Interactives
    , scroll : Float
    }


type alias Function =
    { function : PartiallyAppliedFunction
    , declaration : Declaration
    , pairs : List ( ParameterName, TypeName )
    , return : TypeName
    }


type alias DependencyName =
    ( Elm.Package.Name, Elm.Version.Version )


type alias DependencyBundle =
    { name : DependencyName, project : Elm.Project.Project, docs : List Elm.Docs.Module }


type alias Selections =
    IdDict FunctionName (Result (List String) Selection)


type alias Selection =
    { userModule : List String
    , name : FunctionName
    , combiner : Elm.Expression
    , parameters : List ParameterSelection
    , viewer : Elm.Expression
    , return : TypeName
    }


type alias ParameterSelection =
    { selector : Elm.Expression
    , typeNode : InteractiveElement
    , typeName : TypeName
    , parameterName : ParameterName
    }


type alias InteractiveElement =
    { key : TypeName
    , conversion : RawInteractiveValue -> Result OutputError Value
    , element : FunctionName -> ParameterName -> Maybe RawInteractiveValue -> Element FrontendMsg
    }


type alias Output =
    Result OutputError OutputValue


type alias InputSections =
    Result (List DeadEnd) (List InputSection)


type alias Viewer =
    Value -> Result OutputError (Maybe (Html.Html FrontendMsg))


type InputSection
    = CommentInputSection (Node Markdown)
    | DeclarationInputSection Code (Node Declaration)


type alias ClerkFile =
    { moduleDefinition : Node Module
    , imports : List (Node Import)
    , sections : List InputSection
    , checksum : String
    }


{-| Dictionary of (FunctionName,ParameterName) to user-provided value for that param
-}
type Interactives
    = Interactives (Dict ( String, String ) RawInteractiveValue)


type IdDict kind value
    = IdDict (Dict String value) (kind -> String)



-- Various types of string


{-| To be rendered as markdown
-}
type Markdown
    = Markdown String


{-| The full code of a module
-}
type FullCode
    = FullCode String


{-| A snippet of code
-}
type Code
    = Code String


{-| The name of an interactive function
-}
type FunctionName
    = FunctionName String


{-| The name of a parameter of an interactive function
-}
type ParameterName
    = ParameterName String


{-| What the user puts into a field underneath a function, before validation or parsing
-}
type RawInteractiveValue
    = RawInteractiveValue String


{-| Marked for being output in a monospace section
-}
type OutputError
    = OutputError String
    | OutputEmpty


{-| The result of an interactive function
-}
type OutputValue
    = OutputValue Value
    | OutputHtml (Html.Html FrontendMsg)


{-| A type name from parsing type annotations
-}
type TypeName
    = TypeName String


{-| The name of a file in the pages folder, including the .elm extension
-}
type FileName
    = FileName String


{-| A path to a file relative to the project root
-}
type FilePath
    = FilePath String


{-| The checksum of the contents of a page
-}
type Checksum
    = Checksum String



-- Messages


type FrontendMsg
    = UrlClicked UrlRequest
    | UrlChanged Url
    | NoOpFrontendMsg
    | Startup1GotList (Result Http.Error (List String))
    | Startup4FetchedFile (Result Http.Error String)
    | Startup5FetchedElmJson (Result Http.Error Elm.Project.Project)
    | Startup6FetchedDependency String (Result Http.Error DependencyBundle)
    | Startup6FetchedProjectSource FilePath (Result Http.Error File)
    | Startup7FetchedDefaults (Result Http.Error String)
    | Open1FileName FileName
    | Open2FetchedFile FileName (Result Http.Error String)
    | Open3CreateProject
    | Open4FetchedDisambiguatingFile PackageName FilePath (Result Http.Error File)
    | Open5CreateSelections
    | Open6WroteHost (Result Http.Error ())
    | InteractiveUpdated ( FunctionName, ParameterName ) RawInteractiveValue
    | ReloadFunction FunctionName Int
    | PollScroll
    | PollRefresh
    | NewScroll Float
    | NoOp


type ToBackend
    = NoOpToBackend
    | InteractivesToBackend Interactives
    | NewScrollToBackend Float
    | Startup2RequestStored


type BackendMsg
    = NoOpBackendMsg


type ToFrontend
    = NoOpToFrontend
    | Startup3StoredToFrontend { interactives : Interactives, scroll : Float }


type Section
    = MarkdownSection Markdown
    | CodeSection Code
    | EvaluatedSection Code (Result OutputError OutputValue)
    | InteractiveSection Code FunctionName
    | ErrorSection (List OutputError)
