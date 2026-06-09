module Fluent.Generator.FunctionTest exposing (..)

import Expect
import Fluent.Generator.Function as Function
import Fluent.Parser as Parser
import Test exposing (..)


suite : Test
suite =
    describe "Function module"
        [ describe "fromPattern"
            [ test "with single text" <|
                \_ ->
                    Function.fromPatterns "en" "hello" [ Parser.Text "Hello!" ]
                        |> Expect.equal
                            (Function.NamedFunction "hello" [] "\"Hello!\"")
            , test "with multiple text" <|
                \_ ->
                    Function.fromPatterns "en" "hello" [ Parser.Text "Hello, ", Parser.Text "World!" ]
                        |> Expect.equal
                            (Function.NamedFunction "hello" [] "\"Hello, \" ++ \"World!\"")
            , test "with a variable reference" <|
                \_ ->
                    Function.fromPatterns "en" "hello"
                        [ Parser.Text "Hello, "
                        , Parser.Placeable <|
                            Parser.VariableReference "world"
                        ]
                        |> Expect.equal
                            (Function.NamedFunction "hello" [ ( "world", Function.String ) ] "\"Hello, \" ++ world_")
            ]
        , describe "signature"
            [ test "without variables" <|
                \_ ->
                    Function.NamedFunction "hello" [] "Hello, World!"
                        |> Function.annotation
                        |> Expect.equal "String"
            , test "with a single variable" <|
                \_ ->
                    Function.NamedFunction "hello" [ ( "world", Function.String ) ] "\"Hello, \" ++ world_"
                        |> Function.annotation
                        |> Expect.equal "String -> String"
            , test "with multiple variables" <|
                \_ ->
                    Function.NamedFunction "hello" [ ( "salutation", Function.String ), ( "world", Function.String ) ] "salutation_ ++ world_"
                        |> Function.annotation
                        |> Expect.equal "String -> String -> String"
            ]
        , describe "declaration"
            [ test "without variables" <|
                \_ ->
                    Function.fromPatterns "en" "hello" [ Parser.Text "Hello!" ]
                        |> Function.declaration
                        |> Expect.equal
                            (String.join "\n"
                                [ "hello : String"
                                , "hello ="
                                , "    \"Hello!\""
                                ]
                            )
            , test "with a single variable" <|
                \_ ->
                    Function.fromPatterns "en" "hello"
                        [ Parser.Text "Hello, "
                        , Parser.Placeable <|
                            Parser.VariableReference "world"
                        ]
                        |> Function.declaration
                        |> Expect.equal
                            (String.join "\n"
                                [ "hello : String -> String"
                                , "hello world_ ="
                                , "    \"Hello, \" ++ world_"
                                ]
                            )
            , test "with multiple variables" <|
                \_ ->
                    Function.fromPatterns "en" "hello"
                        [ Parser.Placeable <| Parser.VariableReference "salutation"
                        , Parser.Text ", "
                        , Parser.Placeable <| Parser.VariableReference "world"
                        ]
                        |> Function.declaration
                        |> Expect.equal
                            (String.join "\n"
                                [ "hello : String -> String -> String"
                                , "hello salutation_ world_ ="
                                , "    salutation_ ++ \", \" ++ world_"
                                ]
                            )
            , test "assignment of a multi-word id is stable (no double camelCasing)" <|
                \_ ->
                    Function.fromPatterns "en" "pick-a-book" [ Parser.Text "x" ]
                        |> Function.assignment
                        |> Expect.equal "pickABook"
            , test "with a plural select" <|
                \_ ->
                    Function.fromPatterns "en"
                        "emails"
                        [ Parser.Placeable <|
                            Parser.Select (Parser.VariableReference "count")
                                [ Parser.Variant (Parser.IdentKey "one") [ Parser.Text "You have one." ] False
                                , Parser.Variant (Parser.IdentKey "other")
                                    [ Parser.Placeable (Parser.VariableReference "count"), Parser.Text " emails." ]
                                    True
                                ]
                        ]
                        |> Function.declaration
                        |> Expect.equal
                            (String.join "\n"
                                [ "emails : Int -> String"
                                , "emails count_ ="
                                , "    case Plural.en count_ of"
                                , "        Plural.One ->"
                                , "            \"You have one.\""
                                , ""
                                , "        _ ->"
                                , "            String.fromInt count_ ++ \" emails.\""
                                ]
                            )
            , test "with a string select" <|
                \_ ->
                    Function.fromPatterns "en"
                        "gender"
                        [ Parser.Placeable <|
                            Parser.Select (Parser.VariableReference "gender")
                                [ Parser.Variant (Parser.IdentKey "male") [ Parser.Text "He" ] False
                                , Parser.Variant (Parser.IdentKey "other") [ Parser.Text "They" ] True
                                ]
                        ]
                        |> Function.declaration
                        |> Expect.equal
                            (String.join "\n"
                                [ "gender : String -> String"
                                , "gender gender_ ="
                                , "    case gender_ of"
                                , "        \"male\" ->"
                                , "            \"He\""
                                , ""
                                , "        _ ->"
                                , "            \"They\""
                                ]
                            )
            ]
        ]
