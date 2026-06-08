module Locale.English exposing (locale)


locale :
    { hello : String
    , helloHuman : String -> String
    , kitten : String
    , animals : { cat : String, kitten : String, dog : String }
    , openingBrace : String
    , closingBrace : String
    , blankIsRemoved : String
    , blankIsPreserved : String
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