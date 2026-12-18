module DefaultViewers exposing (..)

import Html exposing (Html)
import InterpreterTypes exposing (Value)


viewerString : String -> Html msg
viewerString string =
    Html.text string


viewerInt : Int -> Html msg
viewerInt int =
    int |> String.fromInt |> Html.text
