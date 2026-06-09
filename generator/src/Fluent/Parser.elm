module Fluent.Parser exposing
    ( Attribute(..)
    , Expression(..)
    , Pattern(..)
    , Placeable(..)
    , Variant(..)
    , VariantKey(..)
    , parse
    )

import Parser exposing ((|.), (|=), Parser, Step(..), getChompedString)


specialLineStartChars : List Char
specialLineStartChars =
    [ '}', '.', '[', '*' ]


type Expression
    = Message Identifier (List Pattern)
    | MessageWithAttributes Identifier (List Attribute)
    | Term Identifier (List Pattern) (List Attribute)
    | Comment String


type Pattern
    = Text String
    | Placeable Placeable


type Placeable
    = MessageReference Identifier
    | TermReference Identifier
    | VariableReference Identifier
    | Quoted String
    | TermAttributeReference Identifier Identifier
    | Select Placeable (List Variant)


type Variant
    = Variant VariantKey (List Pattern) Bool


type VariantKey
    = IdentKey String
    | NumberKey String


type Attribute
    = Attribute Identifier String


type alias Identifier =
    String


parse : String -> Result (List Parser.DeadEnd) (List Expression)
parse =
    Parser.run
        (Parser.loop [] entryHelp)


entry : Parser Expression
entry =
    Parser.oneOf
        [ term, messageOrMessageWithAttributes, comment ]


entryHelp : List Expression -> Parser (Step (List Expression) (List Expression))
entryHelp revEntries =
    Parser.oneOf
        [ Parser.succeed (\entry_ -> Loop (entry_ :: revEntries))
            |= entry
            |. newline
        , Parser.succeed () |> Parser.map (\_ -> Done (List.reverse revEntries))
        ]


messageOrMessageWithAttributes : Parser Expression
messageOrMessageWithAttributes =
    Parser.succeed identity
        |= identifier
        |. inlineSpaces
        |. Parser.symbol "="
        |. inlineSpaces
        |> Parser.andThen
            (\id ->
                Parser.oneOf
                    [ messageWithAttributes id
                    , message id
                    ]
            )


message : String -> Parser Expression
message id =
    Parser.succeed (Message id)
        |. inlineSpaces
        |= (patterns |> nonEmptyList "Pattern")


messageWithAttributes : String -> Parser Expression
messageWithAttributes id =
    Parser.succeed (MessageWithAttributes id)
        |. newline
        |= (attributes |> nonEmptyList "Attributes")


term : Parser Expression
term =
    Parser.succeed Term
        |. Parser.symbol "-"
        |= identifier
        |. inlineSpaces
        |. Parser.symbol "="
        |. inlineSpaces
        |= (patterns |> nonEmptyList "Pattern")
        |= Parser.oneOf
            [ Parser.succeed identity
                |. newline
                |= attributes
            , Parser.succeed []
            ]


placeable : Parser Pattern
placeable =
    Parser.succeed identity
        |. Parser.symbol "{"
        |. Parser.spaces
        |= inlineExpression
        |> Parser.andThen
            (\expr ->
                Parser.oneOf
                    [ Parser.succeed (Select expr)
                        |. Parser.backtrackable Parser.spaces
                        |. Parser.symbol "->"
                        |= variantList
                        |. Parser.spaces
                        |. Parser.symbol "}"
                    , Parser.succeed expr
                        |. Parser.spaces
                        |. Parser.symbol "}"
                    ]
            )
        |> Parser.map Placeable


inlineExpression : Parser Placeable
inlineExpression =
    Parser.oneOf
        [ Parser.succeed VariableReference
            |. Parser.symbol "$"
            |= identifier
        , Parser.succeed (\identifier_ fn -> fn identifier_)
            |. Parser.symbol "-"
            |= identifier
            |= Parser.oneOf
                [ Parser.succeed (\attr -> \identifier_ -> TermAttributeReference identifier_ attr)
                    |. Parser.symbol "."
                    |= identifier
                , Parser.succeed TermReference
                ]
        , Parser.succeed MessageReference
            |= identifier
        , Parser.succeed Quoted
            |= quoted
        ]


variantList : Parser (List Variant)
variantList =
    Parser.loop [] variantListHelp
        |> Parser.andThen
            (\variants ->
                case List.length (List.filter isDefaultVariant variants) of
                    1 ->
                        Parser.succeed variants

                    _ ->
                        Parser.problem "A select expression needs exactly one default variant"
            )


variantListHelp : List Variant -> Parser (Step (List Variant) (List Variant))
variantListHelp revVariants =
    Parser.oneOf
        [ Parser.succeed (\v -> Loop (v :: revVariants))
            |= variant
        , Parser.succeed ()
            |> Parser.map (\_ -> Done (List.reverse revVariants))
        ]


variant : Parser Variant
variant =
    Parser.succeed (\isDefault key pats -> Variant key pats isDefault)
        |. Parser.backtrackable variantPrefix
        |= Parser.oneOf
            [ Parser.succeed True |. Parser.symbol "*"
            , Parser.succeed False
            ]
        |. Parser.symbol "["
        |. inlineSpaces
        |= variantKey
        |. inlineSpaces
        |. Parser.symbol "]"
        |. inlineSpaces
        |= variantPattern


variantPrefix : Parser ()
variantPrefix =
    Parser.succeed ()
        |. inlineSpaces
        |. reqNewline
        |. inlineSpaces


variantKey : Parser VariantKey
variantKey =
    Parser.oneOf
        [ Parser.map NumberKey number
        , Parser.map IdentKey identifier
        ]


variantPattern : Parser (List Pattern)
variantPattern =
    Parser.loop [] variantPatternHelp


variantPatternHelp : List Pattern -> Parser (Step (List Pattern) (List Pattern))
variantPatternHelp revPatterns =
    Parser.oneOf
        [ Parser.succeed (\pat -> Loop (pat :: revPatterns))
            |= pattern
        , Parser.succeed ()
            |> Parser.map (\_ -> Done (List.reverse revPatterns))
        ]


isDefaultVariant : Variant -> Bool
isDefaultVariant (Variant _ _ isDefault) =
    isDefault


number : Parser String
number =
    Parser.getChompedString
        (Parser.succeed ()
            |. Parser.oneOf
                [ Parser.chompIf (\c -> c == '-')
                , Parser.succeed ()
                ]
            |. Parser.chompIf Char.isDigit
            |. Parser.chompWhile Char.isDigit
            |. Parser.oneOf
                [ Parser.succeed ()
                    |. Parser.chompIf (\c -> c == '.')
                    |. Parser.chompWhile Char.isDigit
                , Parser.succeed ()
                ]
        )


identifier : Parser Identifier
identifier =
    Parser.getChompedString <|
        Parser.succeed ()
            |. Parser.chompIf Char.isLower
            |. Parser.chompWhile (\c -> Char.isAlphaNum c || c == '-')


quoted : Parser String
quoted =
    Parser.succeed identity
        |. Parser.spaces
        |. Parser.symbol "\""
        |= (getChompedString <|
                Parser.succeed ()
                    |. Parser.chompUntil "\""
           )
        |. Parser.symbol "\""
        |. Parser.spaces


pattern : Parser Pattern
pattern =
    Parser.oneOf
        [ placeable
        , Parser.map Text text
        ]


inNewLinePattern : Parser Pattern
inNewLinePattern =
    Parser.oneOf
        [ placeable
        , Parser.map Text inNewLineText
        ]


inNewLineText : Parser String
inNewLineText =
    text
        |> Parser.andThen
            (\parsedText ->
                let
                    firstLetter =
                        String.uncons parsedText
                            |> Maybe.map Tuple.first
                            |> Maybe.withDefault '0'
                in
                if List.member firstLetter specialLineStartChars then
                    Parser.problem "Text cannot start with special characters"

                else
                    parsedText
                        |> Parser.succeed
            )


text : Parser String
text =
    let
        isText =
            \c -> c /= '{' && c /= '\n'
    in
    (Parser.backtrackable <| Parser.chompWhile isText)
        |> Parser.getChompedString
        |> Parser.andThen
            (\chomped ->
                if String.isEmpty chomped then
                    Parser.problem "Text is empty"

                else
                    Parser.succeed chomped
            )


patterns : Parser (List Pattern)
patterns =
    Parser.loop [] patternsHelp


patternsHelp : List ( Int, Pattern ) -> Parser (Step (List ( Int, Pattern )) (List Pattern))
patternsHelp revPatterns =
    Parser.oneOf
        [ Parser.succeed (\indent_ pat -> Loop (( indent_, pat ) :: revPatterns))
            |. Parser.backtrackable reqNewline
            |= Parser.backtrackable reqIndent
            |= inNewLinePattern
        , Parser.succeed (\pat -> Loop (( 0, pat ) :: revPatterns))
            |= pattern
        , Parser.succeed ()
            |> Parser.map
                (\_ ->
                    List.reverse revPatterns
                        |> List.map Tuple.second
                        |> Done
                )
        ]


attributes : Parser (List Attribute)
attributes =
    Parser.loop [] attributesHelp


attributesHelp : List Attribute -> Parser (Step (List Attribute) (List Attribute))
attributesHelp revAttribute =
    Parser.oneOf
        [ Parser.succeed (\stmt -> Loop (stmt :: revAttribute))
            |. inlineSpaces
            |= attribute
            |. newline
        , Parser.succeed ()
            |> Parser.map (\_ -> Done (List.reverse revAttribute))
        ]


attribute : Parser Attribute
attribute =
    Parser.succeed Attribute
        |. Parser.symbol "."
        |= identifier
        |. inlineSpaces
        |. Parser.symbol "="
        |. inlineSpaces
        |= (Parser.chompUntilEndOr "\n" |> Parser.getChompedString |> Parser.map String.trim)


dedent : Int -> Parser ()
dedent _ =
    Parser.succeed ()
        |. Parser.spaces


inlineSpaces : Parser ()
inlineSpaces =
    Parser.chompWhile (\c -> c == ' ' || c == '\t')


indent : Parser Int
indent =
    Parser.chompWhile (\c -> c == ' ' || c == '\t')
        |> getChompedString
        |> Parser.map String.length


reqIndent : Parser Int
reqIndent =
    Parser.chompWhile (\c -> c == ' ' || c == '\t')
        |> getChompedString
        |> Parser.map String.length
        |> Parser.andThen
            (\indentSize ->
                if indentSize == 0 then
                    Parser.problem <| "Pattern in a new line needs to be indented"

                else
                    Parser.succeed indentSize
            )


newline : Parser ()
newline =
    Parser.oneOf
        [ Parser.chompWhile (\c -> c == '\n')
        , Parser.end
        ]


reqNewline : Parser ()
reqNewline =
    Parser.chompWhile (\c -> c == '\n')
        |> Parser.getChompedString
        |> Parser.andThen
            (\chomped ->
                if String.length chomped == 0 then
                    Parser.problem "Newline expected"

                else
                    Parser.succeed ()
            )


nonEmptyList : String -> Parser (List a) -> Parser (List a)
nonEmptyList name list =
    list
        |> Parser.andThen
            (\patts ->
                if List.isEmpty patts then
                    Parser.problem <| name ++ " cannot be empty"

                else
                    Parser.succeed patts
            )


comment : Parser Expression
comment =
    let
        chompedComment =
            Parser.chompUntilEndOr "\n" |> Parser.getChompedString
    in
    Parser.map Comment <|
        Parser.oneOf
            [ Parser.succeed identity
                |. Parser.symbol "###"
                |= chompedComment
            , Parser.succeed identity
                |. Parser.symbol "##"
                |= chompedComment
            , Parser.succeed identity
                |. Parser.symbol "#"
                |= chompedComment
            ]
