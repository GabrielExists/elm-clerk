module ClerkFile exposing (..)

import Elm.Parser.Comments as Comments
import Elm.Parser.Declarations
import Elm.Parser.Imports exposing (importDefinition)
import Elm.Parser.Layout as Layout
import Elm.Parser.Modules exposing (moduleDefinition)
import Elm.Syntax.Comments as Comments
import Elm.Syntax.Declaration exposing (Declaration(..))
import Elm.Syntax.File exposing (File)
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.Syntax.Range exposing (Range)
import Hash
import Parser exposing (DeadEnd)
import ParserFast
import ParserWithComments exposing (WithComments)
import Regex
import SynRope as Rope exposing (Rope)
import Types exposing (BackendMsg(..), Checksum(..), ClerkFile, Code(..), Constant, DependencyBundle, DependencyName, FileName(..), FrontendModel, FrontendMsg(..), FullCode(..), Function, FunctionName(..), IdDict, InputSection(..), InputSections, InteractiveElement, Interactives(..), Markdown(..), Output, OutputError(..), OutputValue(..), ParameterName(..), RawInteractiveValue(..), Section(..), ToBackend(..), ToFrontend(..), TypeName(..), Viewer)


parseFile : FullCode -> Result (List DeadEnd) ClerkFile
parseFile (FullCode fullSource) =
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
                    , checksum = normalizedSource |> Hash.fromString |> Hash.toString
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


fileFromClerkFile : ClerkFile -> File
fileFromClerkFile clerkFile =
    let
        collectBoth : List InputSection -> List (Node Comments.Comment) -> List (Node Declaration) -> ( List (Node Comments.Comment), List (Node Declaration) )
        collectBoth list firsts seconds =
            case list of
                head :: tail ->
                    case head of
                        CommentInputSection first ->
                            collectBoth tail (Node.map (\(Markdown comment) -> comment) first :: firsts) seconds

                        DeclarationInputSection _ second ->
                            collectBoth tail firsts (second :: seconds)

                [] ->
                    ( List.reverse firsts, List.reverse seconds )

        ( comments, declarations ) =
            collectBoth clerkFile.sections [] []
    in
    { moduleDefinition = clerkFile.moduleDefinition
    , imports = clerkFile.imports
    , declarations = declarations
    , comments = comments
    }


{-| Range extraction strongly inspired by lue-bird's implementation called "sourceExtractInRange" from elm-review-mini
-}
extractFromRange : Range -> String -> Code
extractFromRange range source =
    source
        |> String.lines
        |> List.drop (range.start.row - 1)
        |> List.take (range.end.row - range.start.row + 1)
        |> listLocalExtraLastMap (String.left (range.end.column - 1))
        |> String.join "\n"
        |> String.dropLeft (range.start.column - 1)
        |> Code


listLocalExtraLastMap : (a -> a) -> (List a -> List a)
listLocalExtraLastMap mapper lines =
    case List.reverse lines of
        [] ->
            lines

        first :: rest ->
            List.reverse (mapper first :: rest)
