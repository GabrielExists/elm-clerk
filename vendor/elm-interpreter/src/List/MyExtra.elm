module List.MyExtra exposing (deduplicateByKey, groupBy, iterateN)

{-| Extra functions for lists

@docs deduplicateByKey, groupBy, iterateN

-}

import FastSet as Set exposing (Set)
import List.Extra


{-| Groups a list by a key.
f: A function to determin a key from the element
list: input collection
return value: a list of tuples of the key, and all items which yield that key
-}
groupBy : (a -> b) -> List a -> List ( b, List a )
groupBy f list =
    list
        |> List.Extra.groupWhile (\l r -> f l == f r)
        |> List.map (\( head, tail ) -> ( f head, head :: tail ))


{-| Repeatedly applies a function to a state, and saves every visited state in the output
n: Number of times to apply the function
f: function to apply
x: initial state
-}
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


{-| Takes a list and a way to determine a key for it, and removes all but the first of each key.
-}
deduplicateByKey : (a -> comparable) -> List a -> List a
deduplicateByKey keySelector list =
    List.foldr (deduplicateByKeyAux keySelector) ( Set.empty, [] ) list
        |> Tuple.second


deduplicateByKeyAux : (a -> comparable) -> a -> ( Set comparable, List a ) -> ( Set comparable, List a )
deduplicateByKeyAux keySelector item ( set, output ) =
    let
        key =
            keySelector item
    in
    if Set.member key set then
        ( set, output )

    else
        ( Set.insert key set, item :: output )
