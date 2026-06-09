module Locale exposing (Locale, hello, helloHuman, kitten, animals, openingBrace, closingBrace, blankIsRemoved, blankIsPreserved, emails, gender)


type alias Locale =
    { hello : String
    , helloHuman : String -> String
    , kitten : String
    , animals : { cat : String, kitten : String, dog : String }
    , openingBrace : String
    , closingBrace : String
    , blankIsRemoved : String
    , blankIsPreserved : String
    , emails : Int -> String
    , gender : String -> String
    }


hello : Locale -> String
hello locale =
    locale.hello


helloHuman : String -> Locale -> String
helloHuman humanName_ locale =
    locale.helloHuman humanName_


kitten : Locale -> String
kitten locale =
    locale.kitten


animals : { cat : Locale -> String, kitten : Locale -> String, dog : Locale -> String }
animals =
    { cat = \locale -> locale.animals.cat
    , kitten = \locale -> locale.animals.kitten
    , dog = \locale -> locale.animals.dog
    }


openingBrace : Locale -> String
openingBrace locale =
    locale.openingBrace


closingBrace : Locale -> String
closingBrace locale =
    locale.closingBrace


blankIsRemoved : Locale -> String
blankIsRemoved locale =
    locale.blankIsRemoved


blankIsPreserved : Locale -> String
blankIsPreserved locale =
    locale.blankIsPreserved


emails : Int -> Locale -> String
emails count_ locale =
    locale.emails count_


gender : String -> Locale -> String
gender gender_ locale =
    locale.gender gender_