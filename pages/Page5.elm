module Page5 exposing (..)

import Page4


xValueMirror : Int
xValueMirror =
    Page4.xValue


addSecond =
    Page4.add


iterateN : Int -> (a -> a) -> a -> List a
iterateN n f x =
    iterateNHelp n f x [] |> List.reverse


iterateNHelp : Int -> (a -> a) -> a -> List a -> List a
iterateNHelp n f x acc =
    case n of
        0 ->
            acc

        _ ->
            iterateNHelp (n - 1) f (f x) (x :: acc)
