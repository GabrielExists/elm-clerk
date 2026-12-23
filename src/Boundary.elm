module Boundary exposing (..)

import Element exposing (Element)
import Element.Font as Font
import Element.Input
import Elm
import Elm.Syntax.Declaration exposing (Declaration(..))
import Elm.Syntax.Node as Node exposing (Node)
import Elm.Syntax.Pattern exposing (Pattern(..))
import Elm.Syntax.TypeAnnotation as TypeAnnotation exposing (TypeAnnotation)
import IdDict
import InterpreterTypes exposing (Value(..))
import Kernel
import List.Extra
import Result.Extra
import ToString exposing (annotationToString, patternToString)
import Types exposing (FrontendMsg(..), FunctionName(..), IdDict, InteractiveElement, OutputError(..), ParameterName(..), RawInteractiveValue(..), TypeName(..))
import Value



-- SELECTORS
-- This is helping generating glue for host code, the boundary between elm-clerk main code and the pages


getSelectorFromTypeName : TypeName -> Result String Elm.Expression
getSelectorFromTypeName (TypeName typeName) =
    case typeName of
        "Basics.Bool" ->
            Elm.value
                { importFrom = [ "Kernel" ]
                , name = "bool"
                , annotation = Nothing
                }
                |> Ok

        "Basics.Char" ->
            Elm.value
                { importFrom = [ "Kernel" ]
                , name = "char"
                , annotation = Nothing
                }
                |> Ok

        "Basics.Int" ->
            Elm.value
                { importFrom = [ "Kernel" ]
                , name = "int"
                , annotation = Nothing
                }
                |> Ok

        "Basics.Float" ->
            Elm.value
                { importFrom = [ "Kernel" ]
                , name = "float"
                , annotation = Nothing
                }
                |> Ok

        "String.String" ->
            Elm.value
                { importFrom = [ "Kernel" ]
                , name = "string"
                , annotation = Nothing
                }
                |> Ok

        "Html.Html msg" ->
            Elm.value
                { importFrom = [ "Kernel" ]
                , name = "html"
                , annotation = Nothing
                }
                |> Ok

        _ ->
            case removeStartsWith "List " typeName of
                Just inner ->
                    getSelectorFromTypeName
                        (TypeName inner)
                        |> Result.map
                            (\innerType ->
                                Elm.apply
                                    (Elm.value
                                        { importFrom = [ "Kernel" ]
                                        , name = "list"
                                        , annotation = Nothing
                                        }
                                    )
                                    [ innerType
                                    ]
                            )

                _ ->
                    Err typeName


getViewerFromTypeName : IdDict TypeName Elm.Expression -> TypeName -> Result String Elm.Expression
getViewerFromTypeName viewers ((TypeName typeNameString) as typeName) =
    if String.startsWith "Html " typeNameString || String.startsWith "Html.Html " typeNameString then
        Elm.value
            { importFrom = []
            , name = "identity"
            , annotation = Nothing
            }
            |> Ok

    else
        case IdDict.get typeName viewers of
            Just expression ->
                Ok expression

            _ ->
                Err ("Couldn't find viewer for " ++ typeNameString)


removeStartsWith : String -> String -> Maybe String
removeStartsWith needle haystack =
    if String.startsWith needle haystack then
        Just <| String.dropLeft (String.length needle) haystack

    else
        Nothing



-- INTERACTIVE
-- This is the boundary between text written into an interactive text field and an interpreted value, ready for application


typeNodeMap : IdDict TypeName InteractiveElement
typeNodeMap =
    [ interactiveElementInt
    , interactiveElementChar
    , interactiveElementString
    ]
        |> List.map
            (\x ->
                ( x.key
                , x
                )
            )
        |> IdDict.fromList (\(TypeName name) -> name)


interactiveElementInt : InteractiveElement
interactiveElementInt =
    let
        conversion : RawInteractiveValue -> Result OutputError Value
        conversion (RawInteractiveValue text) =
            text
                |> String.toInt
                |> Result.fromMaybe "Couldn't parse!"
                |> Result.map Kernel.int.toValue
                |> Result.mapError OutputError
    in
    { key = TypeName "Basics.Int"
    , conversion = conversion
    , element = viewTextInput "Int"
    }


interactiveElementChar : InteractiveElement
interactiveElementChar =
    let
        conversion : RawInteractiveValue -> Result OutputError Value
        conversion (RawInteractiveValue text) =
            (if String.length text == 1 then
                String.toList text |> List.head

             else
                Nothing
            )
                |> Result.fromMaybe "Not exactly one character"
                |> Result.map Kernel.char.toValue
                |> Result.mapError OutputError
    in
    { key = TypeName "Char.Char"
    , conversion = conversion
    , element = viewTextInput "Char"
    }


interactiveElementString : InteractiveElement
interactiveElementString =
    let
        conversion : RawInteractiveValue -> Result OutputError Value
        conversion (RawInteractiveValue text) =
            text
                |> Kernel.string.toValue
                |> Ok
    in
    { key = TypeName "String.String"
    , conversion = conversion
    , element = viewTextInput "String"
    }


viewTextInput : String -> FunctionName -> ParameterName -> Maybe RawInteractiveValue -> Element FrontendMsg
viewTextInput typeName functionName (ParameterName parameterName) maybeRawValue =
    let
        maybeValue : Maybe String
        maybeValue =
            maybeRawValue |> Maybe.map (\(RawInteractiveValue x) -> x)
    in
    Element.row [ Element.padding 6 ]
        [ Element.Input.text
            []
            { onChange = \x -> InteractiveUpdated ( functionName, ParameterName parameterName ) (RawInteractiveValue x)
            , text = Maybe.withDefault "" maybeValue
            , placeholder = Nothing
            , label =
                Element.Input.labelAbove
                    [ Font.family
                        [ Font.typeface "Fira Code"
                        , Font.monospace
                        ]
                    , Font.size 16
                    , Element.paddingXY 6 0
                    ]
                    (Element.text (parameterName ++ " : " ++ typeName ++ " = " ++ Maybe.withDefault "" maybeValue))
            }
        ]



-- PARSE TOGETHER
-- The boundary between the plaintext page code and lists of parameters, either as type names, binding names or values


parseReturnType : List TypeAnnotation -> Result OutputError TypeName
parseReturnType ann =
    List.Extra.last ann
        |> Result.fromMaybe (OutputError "No last part of annotation for return type")
        |> Result.map annotationToString
        |> Result.map TypeName


parseTogether : List Pattern -> Declaration -> Int -> Result OutputError ( List ( ParameterName, TypeName ), TypeName )
parseTogether patterns declaration numApplied =
    let
        patternsWithPlaceholders =
            patterns
                ++ [ VarPattern "_first"
                   , VarPattern "_second"
                   , VarPattern "_third"
                   , VarPattern "_fourth"
                   , VarPattern "_fifth"
                   , VarPattern "_sixth"
                   , VarPattern "_seventh"
                   , VarPattern "_eighth"
                   , VarPattern "_ninth"
                   ]
    in
    declarationTypeAnnotation declaration
        |> Result.map bigAnnotationToList
        |> Result.andThen
            (\ann ->
                List.map2 Tuple.pair (List.drop numApplied patternsWithPlaceholders) ann
                    |> Result.Extra.combineMap parseTogetherSingle
                    |> Result.map List.concat
                    |> Result.andThen
                        (\list ->
                            parseReturnType ann
                                |> Result.map (\returnType -> ( list, returnType ))
                        )
            )


parseTogetherFromAnnotations : List Pattern -> List TypeAnnotation -> Result OutputError ( List ( ParameterName, TypeName ), TypeName )
parseTogetherFromAnnotations patterns ann =
    let
        patternsWithPlaceholders =
            patterns
                ++ [ VarPattern "_first"
                   , VarPattern "_second"
                   , VarPattern "_third"
                   , VarPattern "_fourth"
                   , VarPattern "_fifth"
                   , VarPattern "_sixth"
                   , VarPattern "_seventh"
                   , VarPattern "_eighth"
                   , VarPattern "_ninth"
                   ]

        annParameters =
            ann
                |> List.reverse
                |> List.drop 1
                |> List.reverse
    in
    List.map2 Tuple.pair (Debug.log "patterns" patternsWithPlaceholders) (Debug.log "ann" annParameters)
        |> Result.Extra.combineMap parseTogetherSingle
        |> Result.map List.concat
        |> Result.andThen
            (\list ->
                parseReturnType ann
                    |> Result.map (\returnType -> ( list, returnType ))
            )


parseTogetherSingle : ( Pattern, TypeAnnotation ) -> Result OutputError (List ( ParameterName, TypeName ))
parseTogetherSingle ( pattern, annotation ) =
    case ( pattern, annotation ) of
        --( TuplePattern patterns, TypeAnnotation.Tupled annotations ) ->
        --    List.map2 Tuple.pair (patterns |> List.map Node.value) (annotations |> List.map Node.value)
        --        |> Result.Extra.combineMap parseTogetherSingle
        --        |> Result.map List.concat
        --( RecordPattern patterns, TypeAnnotation.Record record ) ->
        --    Err "record not implemented"
        --(UnConsPattern head rest, TypeAnnotation. )->
        --ListPattern (List (Node Pattern))
        --VarPattern String
        ( VarPattern binding, TypeAnnotation.Typed moduleNode annotations ) ->
            let
                typeName : String
                typeName =
                    moduleNode
                        |> Node.value
                        |> (\( moduleName, name ) -> moduleName ++ [ name ])
                        |> String.join "."

                fullTypeName : String
                fullTypeName =
                    typeName
                        :: (annotations
                                |> List.map Node.value
                                |> List.map annotationToString
                           )
                        |> String.join " "
            in
            Ok [ ( ParameterName binding, TypeName fullTypeName ) ]

        --NamedPattern QualifiedNameRef (List (Node Pattern))
        --AsPattern (Node Pattern) (Node String)
        --ParenthesizedPattern (Node Pattern)
        ( p, a ) ->
            Err (OutputError ("Can't handle variables of type " ++ (a |> annotationToString) ++ " with binding " ++ (p |> patternToString)))


parseValuesTogether : List Pattern -> List Value -> Result OutputError (List ( ParameterName, Value ))
parseValuesTogether patterns alreadyApplied =
    List.map2 Tuple.pair patterns alreadyApplied
        |> Result.Extra.combineMap parseValuesTogetherSingle
        |> Result.map List.concat


parseValuesTogetherSingle : ( Pattern, Value ) -> Result OutputError (List ( ParameterName, Value ))
parseValuesTogetherSingle ( pattern, rootValue ) =
    case ( pattern, rootValue ) of
        ( TuplePattern [ firstBinding, secondBinding ], Tuple first second ) ->
            [ ( Node.value firstBinding, first ), ( Node.value secondBinding, second ) ]
                |> Result.Extra.combineMap parseValuesTogetherSingle
                |> Result.map List.concat

        ( VarPattern binding, value ) ->
            Ok [ ( ParameterName binding, value ) ]

        ( p, v ) ->
            Err (OutputError ("Can't apply variables with value " ++ (v |> Value.toString) ++ " with binding " ++ (p |> patternToString)))


declarationTypeAnnotation : Declaration -> Result OutputError TypeAnnotation
declarationTypeAnnotation declaration =
    case declaration of
        FunctionDeclaration function ->
            function
                |> .signature
                |> Maybe.map Ok
                |> Maybe.withDefault (Err (OutputError "No type annotations found."))
                |> Result.map Node.value
                |> Result.map .typeAnnotation
                |> Result.map Node.value

        _ ->
            Err (OutputError "Not a function declaration")


declarationPatterns : Declaration -> List (Node Pattern)
declarationPatterns declaration =
    case declaration of
        FunctionDeclaration function ->
            function
                |> .declaration
                |> Node.value
                |> .arguments

        _ ->
            []


bigAnnotationToList : TypeAnnotation -> List TypeAnnotation
bigAnnotationToList annotation =
    case annotation of
        TypeAnnotation.FunctionTypeAnnotation first second ->
            (first
                |> Node.value
            )
                :: (second
                        |> Node.value
                        |> bigAnnotationToList
                   )

        other ->
            [ other ]
