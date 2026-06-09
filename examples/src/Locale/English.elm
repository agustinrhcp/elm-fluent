module Locale.English exposing (locale)


import Fluent.Plural as Plural


locale :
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
locale = 
    { hello = hello
    , helloHuman = helloHuman
    , kitten = kitten
    , animals = { cat = "Gato", kitten = "Un { -kitten }", dog = "Perro" }
    , openingBrace = openingBrace
    , closingBrace = closingBrace
    , blankIsRemoved = blankIsRemoved
    , blankIsPreserved = blankIsPreserved
    , emails = emails
    , gender = gender
    }


hello : String
hello =
    "Alohomora"


helloHuman : String -> String
helloHuman humanName_ =
    "Alohomora " ++ humanName_


kitten : String
kitten =
    "Gatitooo"


openingBrace : String
openingBrace =
    "This message features an opening curly brace: " ++ "{" ++ "."


closingBrace : String
closingBrace =
    "This message features a closing curly brace: " ++ "}" ++ "."


blankIsRemoved : String
blankIsRemoved =
    "This message starts with no blanks."


blankIsPreserved : String
blankIsPreserved =
    "    " ++ "This message starts with 4 spaces."


emails : Int -> String
emails count_ =
    case count_ of
        0 ->
            "You have no unread emails."

        _ ->
            case Plural.en count_ of
                Plural.One ->
                    "You have one unread email."

                _ ->
                    "You have " ++ String.fromInt count_ ++ " unread emails."


gender : String -> String
gender gender_ =
    case gender_ of
        "male" ->
            "He"

        "female" ->
            "She"

        _ ->
            "They"