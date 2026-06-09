module Fluent.Plural exposing (Category(..), en, es)

{-| CLDR plural categories and per-language rules, used by code generated from
select expressions with plural-category variant keys.

@docs Category, en, es

-}


{-| The CLDR plural categories. A given language only ever uses a subset.
-}
type Category
    = Zero
    | One
    | Two
    | Few
    | Many
    | Other


{-| English plural category for an integer count.
-}
en : Int -> Category
en n =
    if n == 1 then
        One

    else
        Other


{-| Spanish plural category for an integer count.
-}
es : Int -> Category
es n =
    if n == 1 then
        One

    else
        Other
