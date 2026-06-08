module Fluent.Generator.Function exposing (ArgType(..), Function(..), annotation, argsAnnotation, arity, assignment, declaration, fromPatterns, params)

import Fluent.Parser as Parser
import String.Case as Case


type Function
    = NamedFunction String (List ( String, ArgType )) String


type ArgType
    = String
    | Integer


fromPatterns : String -> List Parser.Pattern -> Function
fromPatterns name_ patterns =
    let
        emptyFn =
            NamedFunction (Case.toCamelCaseLower name_) [] ""
    in
    patterns
        |> List.foldl
            (\pattern acc ->
                let
                    (NamedFunction name args definition) =
                        acc
                in
                case pattern of
                    Parser.Text text ->
                        NamedFunction name args (concatDefinition definition <| quoteText text)

                    Parser.Placeable (Parser.VariableReference varName) ->
                        NamedFunction
                            name
                            (concatArg args ( varName, String ))
                            (concatDefinition definition (varName |> Case.toCamelCaseLower |> suffixVarName))

                    Parser.Placeable (Parser.Quoted text) ->
                        NamedFunction name args (concatDefinition definition <| quoteText text)

                    Parser.Placeable (Parser.TermReference term) ->
                        NamedFunction
                            name
                            args
                            (concatDefinition definition (Case.toCamelCaseLower term))

                    _ ->
                        acc
            )
            emptyFn


quoteText : String -> String
quoteText str =
    "\"" ++ str ++ "\""


concatDefinition : String -> String -> String
concatDefinition definition text =
    if String.isEmpty definition then
        text

    else
        definition ++ " ++ " ++ text


concatArg : List ( String, ArgType ) -> ( String, ArgType ) -> List ( String, ArgType )
concatArg args arg =
    if List.member arg args then
        args

    else
        args ++ [ arg ]


annotation : Function -> String
annotation fn =
    argsAnnotation fn
        |> (\argsAnnot ->
                if String.isEmpty argsAnnot then
                    "String"

                else
                    argsAnnot ++ " -> String"
           )


argsAnnotation : Function -> String
argsAnnotation (NamedFunction _ args _) =
    case args of
        [] ->
            ""

        _ ->
            [ args
                |> List.map
                    (\( _, argType ) ->
                        case argType of
                            String ->
                                "String"

                            Integer ->
                                "Int"
                    )
                |> String.join " -> "
            ]
                |> String.join ""


params : Function -> String
params (NamedFunction _ args _) =
    if List.isEmpty args then
        ""

    else
        " "
            ++ (args
                    |> List.map (Tuple.first >> Case.toCamelCaseLower >> suffixVarName)
                    |> String.join " "
               )


declaration : Function -> String
declaration ((NamedFunction name _ body) as fn) =
    [ name ++ " : " ++ annotation fn
    , name ++ params fn ++ " ="
    , "    " ++ body
    ]
        |> String.join "\n"


assignment : Function -> String
assignment (NamedFunction name _ _) =
    Case.toCamelCaseLower name


arity : Function -> Int
arity (NamedFunction _ args _) =
    List.length args


suffixVarName : String -> String
suffixVarName varName =
    varName ++ "_"
