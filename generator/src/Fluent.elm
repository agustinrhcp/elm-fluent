module Fluent exposing (generate, interface, parse)

import Fluent.Generator as Generator
import Fluent.Parser as Parser exposing (Expression)
import Parser exposing (DeadEnd)


parse : String -> Result (List DeadEnd) (List Expression)
parse =
    Parser.parse


generate : String -> String -> Result (List DeadEnd) ( String, String )
generate language ftl =
    ftl
        |> parse
        |> Result.map (Generator.toString << Generator.locale language)


interface : String -> String -> Result (List DeadEnd) ( String, String )
interface output ftl =
    ftl
        |> parse
        |> Result.map (Generator.interface output << Generator.locale output)
        |> Result.map (Tuple.pair output)
