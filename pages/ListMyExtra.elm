module ListMyExtra exposing (deduplicateByKey)

{-| Extra functions for lists

@docs deduplicateByKey, groupBy, iterateN

-}

import FastSet as Set exposing (Set)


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
