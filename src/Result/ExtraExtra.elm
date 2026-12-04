module Result.ExtraExtra exposing (reverseCombineMap)

{-| Helpers for `Result` on top of those from `Result.Extra`
-}


{-| Same as `Result.Extra.combineMap` but faster as it doesn't reverse the order.
-}
reverseCombineMap : (a -> Result x b) -> List a -> List b -> Result x (List b)
reverseCombineMap f list acc =
    case list of
        head :: tail ->
            case f head of
                Ok a ->
                    reverseCombineMap f tail (a :: acc)

                Err x ->
                    Err x

        [] ->
            Ok acc
