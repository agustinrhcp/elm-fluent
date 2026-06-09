module Fluent.ParserTest exposing (suite)

import Expect
import Fluent.Parser as Fluent
import Test exposing (..)


suite : Test
suite =
    describe "The Fluent module"
        [ describe "parsing"
            [ describe "A simple variable"
                [ test "works" <|
                    \_ ->
                        Fluent.parse "hello = Hello, World!"
                            |> Expect.equal
                                (Ok <|
                                    List.singleton <|
                                        Fluent.Message "hello"
                                            [ Fluent.Text "Hello, World!" ]
                                )
                ]
            , describe "A simple variable with leading spaces"
                [ test "works" <|
                    \_ ->
                        Fluent.parse "hello =       Hello, World!"
                            |> Expect.equal
                                (Ok <|
                                    List.singleton <|
                                        Fluent.Message "hello"
                                            [ Fluent.Text "Hello, World!" ]
                                )
                ]
            , describe "A simple term"
                [ test "works" <|
                    \_ ->
                        Fluent.parse "-hello = Hello, World!"
                            |> Expect.equal
                                (Ok <|
                                    List.singleton <|
                                        Fluent.Term "hello"
                                            [ Fluent.Text "Hello, World!" ]
                                            []
                                )
                ]
            , test "a term with attributes" <|
                \_ ->
                    Fluent.parse "-hello = Hello, World!\n    .attr = value"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Term "hello"
                                        [ Fluent.Text "Hello, World!" ]
                                        [ Fluent.Attribute "attr" "value" ]
                            )
            , test "A multiline assignment" <|
                \_ ->
                    Fluent.parse "multi = This \n        Text \n  Spans \n  Multiple \n  Lines"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message
                                        "multi"
                                        [ Fluent.Text "This "
                                        , Fluent.Text "Text "
                                        , Fluent.Text "Spans "
                                        , Fluent.Text "Multiple "
                                        , Fluent.Text "Lines"
                                        ]
                            )
            , test "message with placeable term" <|
                \_ ->
                    Fluent.parse "brand = { -brand-name }"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message "brand"
                                        [ Fluent.Placeable <| Fluent.TermReference "brand-name" ]
                            )
            , test "message with placeable message" <|
                \_ ->
                    Fluent.parse "brand = { brand-name }"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message
                                        "brand"
                                        [ Fluent.Placeable <| Fluent.MessageReference "brand-name" ]
                            )
            , test "message with text and placeable message" <|
                \_ ->
                    Fluent.parse "hello = Hello, { world }"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message
                                        "hello"
                                        [ Fluent.Text "Hello, "
                                        , Fluent.Placeable <| Fluent.MessageReference "world"
                                        ]
                            )
            , test "message with a variable reference" <|
                \_ ->
                    Fluent.parse "hello = Hello, { $world }!"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message
                                        "hello"
                                        [ Fluent.Text "Hello, "
                                        , Fluent.Placeable <| Fluent.VariableReference "world"
                                        , Fluent.Text "!"
                                        ]
                            )
            , test "message with a variable reference that ends with a dot" <|
                \_ ->
                    Fluent.parse "hello = Hello, { $world }."
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message
                                        "hello"
                                        [ Fluent.Text "Hello, "
                                        , Fluent.Placeable <| Fluent.VariableReference "world"
                                        , Fluent.Text "."
                                        ]
                            )
            , test "message with a variable reference in the middle of a sentance" <|
                \_ ->
                    Fluent.parse "hello = for { $world } say hello"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message
                                        "hello"
                                        [ Fluent.Text "for "
                                        , Fluent.Placeable <| Fluent.VariableReference "world"
                                        , Fluent.Text " say hello"
                                        ]
                            )
            , test "message with a term attribute reference" <|
                \_ ->
                    Fluent.parse "hello = Hello, { -world.attr }!"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message
                                        "hello"
                                        [ Fluent.Text "Hello, "
                                        , Fluent.Placeable <| Fluent.TermAttributeReference "world" "attr"
                                        , Fluent.Text "!"
                                        ]
                            )
            , test "empty message" <|
                \_ -> Fluent.parse "hello =" |> Expect.err
            , test "empty message with newline" <|
                \_ -> Fluent.parse "hello =\n something else" |> Expect.err
            , test "message with attributes" <|
                \_ ->
                    Fluent.parse "animals =\n    .cat = Gato\n     .dog = Perro\n"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.MessageWithAttributes
                                        "animals"
                                        [ Fluent.Attribute "cat" "Gato"
                                        , Fluent.Attribute "dog" "Perro"
                                        ]
                            )
            , test "multiple entries" <|
                \_ ->
                    Fluent.parse "hello = Alohomora\nhello-human = Alohomora { $human-name }"
                        |> Expect.equal
                            (Ok <|
                                [ Fluent.Message
                                    "hello"
                                    [ Fluent.Text "Alohomora"
                                    ]
                                , Fluent.Message
                                    "hello-human"
                                    [ Fluent.Text "Alohomora "
                                    , Fluent.Placeable <| Fluent.VariableReference "human-name"
                                    ]
                                ]
                            )
            , test "quoted placeable" <|
                \_ ->
                    Fluent.parse "hello = Hello, {\"world\"}"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message
                                        "hello"
                                        [ Fluent.Text "Hello, "
                                        , Fluent.Placeable <| Fluent.Quoted "world"
                                        ]
                            )
            , test "select expression with plural categories" <|
                \_ ->
                    Fluent.parse "emails = { $count ->\n    [one] You have one.\n   *[other] You have many.\n}"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message "emails"
                                        [ Fluent.Placeable <|
                                            Fluent.Select (Fluent.VariableReference "count")
                                                [ Fluent.Variant (Fluent.IdentKey "one") [ Fluent.Text "You have one." ] False
                                                , Fluent.Variant (Fluent.IdentKey "other") [ Fluent.Text "You have many." ] True
                                                ]
                                        ]
                            )
            , test "select expression with number key and inner placeable" <|
                \_ ->
                    Fluent.parse "emails = { $count ->\n    [0] No emails.\n   *[other] { $count } emails.\n}"
                        |> Expect.equal
                            (Ok <|
                                List.singleton <|
                                    Fluent.Message "emails"
                                        [ Fluent.Placeable <|
                                            Fluent.Select (Fluent.VariableReference "count")
                                                [ Fluent.Variant (Fluent.NumberKey "0") [ Fluent.Text "No emails." ] False
                                                , Fluent.Variant (Fluent.IdentKey "other")
                                                    [ Fluent.Placeable (Fluent.VariableReference "count")
                                                    , Fluent.Text " emails."
                                                    ]
                                                    True
                                                ]
                                        ]
                            )
            , test "select with no default fails" <|
                \_ ->
                    Fluent.parse "emails = { $count ->\n    [one] One.\n    [other] Many.\n}"
                        |> Expect.err
            ]
        ]
