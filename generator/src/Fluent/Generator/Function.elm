module Fluent.Generator.Function exposing (ArgType(..), Function(..), annotation, argsAnnotation, arity, assignment, declaration, fromPatterns, params)

import Fluent.Parser as Parser
import String.Case as Case


type Function
    = NamedFunction String (List ( String, ArgType )) String


type ArgType
    = String
    | Integer


fromPatterns : String -> String -> List Parser.Pattern -> Function
fromPatterns lang name_ patterns =
    case patterns of
        [ Parser.Placeable (Parser.Select selector variants) ] ->
            selectFunction lang name_ selector variants

        _ ->
            fromFlatPatterns name_ patterns


fromFlatPatterns : String -> List Parser.Pattern -> Function
fromFlatPatterns name_ patterns =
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
    , if String.contains "\n" body then
        body

      else
        "    " ++ body
    ]
        |> String.join "\n"


assignment : Function -> String
assignment (NamedFunction name _ _) =
    name


arity : Function -> Int
arity (NamedFunction _ args _) =
    List.length args


suffixVarName : String -> String
suffixVarName varName =
    varName ++ "_"



-- SELECT EXPRESSIONS


type Kind
    = Numeric
    | Stringy


pluralCategories : List String
pluralCategories =
    [ "zero", "one", "two", "few", "many", "other" ]


selectFunction : String -> String -> Parser.Placeable -> List Parser.Variant -> Function
selectFunction lang name_ selector variants =
    let
        selName =
            selectorName selector

        selVar =
            selName |> Case.toCamelCaseLower |> suffixVarName

        kind =
            selectorKind variants

        ( argType, numericSel ) =
            case kind of
                Numeric ->
                    ( Integer, Case.toCamelCaseLower selName )

                Stringy ->
                    ( String, "" )
    in
    NamedFunction
        (Case.toCamelCaseLower name_)
        [ ( selName, argType ) ]
        (renderSelect lang selVar kind numericSel variants)


selectorName : Parser.Placeable -> String
selectorName selector =
    case selector of
        Parser.VariableReference name ->
            name

        _ ->
            "selector"


selectorKind : List Parser.Variant -> Kind
selectorKind variants =
    let
        hasNonCategory =
            variants
                |> List.any
                    (\(Parser.Variant key _ _) ->
                        case key of
                            Parser.IdentKey k ->
                                not (List.member k pluralCategories)

                            Parser.NumberKey _ ->
                                False
                    )
    in
    if hasNonCategory then
        Stringy

    else
        Numeric


renderSelect : String -> String -> Kind -> String -> List Parser.Variant -> String
renderSelect lang selVar kind numericSel variants =
    let
        ( defaults, nonDefaults ) =
            List.partition isDefault variants

        defaultBody =
            case defaults of
                (Parser.Variant _ pats _) :: _ ->
                    renderBody numericSel pats

                [] ->
                    "\"\""
    in
    case kind of
        Stringy ->
            renderCase 4
                selVar
                (nonDefaults
                    |> List.map
                        (\(Parser.Variant key pats _) ->
                            ( quoteText (keyString key), renderBody numericSel pats )
                        )
                )
                defaultBody

        Numeric ->
            let
                ( numberVs, catVs ) =
                    nonDefaults |> List.partition hasNumberKey

                categoryCase indent =
                    renderCase indent
                        ("Plural." ++ lang ++ " " ++ selVar)
                        (catVs
                            |> List.map
                                (\(Parser.Variant key pats _) ->
                                    ( "Plural." ++ Case.toCamelCaseUpper (keyString key)
                                    , renderBody numericSel pats
                                    )
                                )
                        )
                        defaultBody
            in
            if List.isEmpty numberVs then
                categoryCase 4

            else
                renderCase 4
                    selVar
                    (numberVs
                        |> List.map
                            (\(Parser.Variant key pats _) ->
                                ( keyString key, renderBody numericSel pats )
                            )
                    )
                    (categoryCase 12)


renderCase : Int -> String -> List ( String, String ) -> String -> String
renderCase headCol scrutinee branches fallback =
    let
        pad n =
            String.repeat n " "

        renderBranch ( pat, body ) =
            pad (headCol + 4) ++ pat ++ " ->\n" ++ placeBody (headCol + 8) body
    in
    pad headCol
        ++ "case "
        ++ scrutinee
        ++ " of\n"
        ++ (List.map renderBranch (branches ++ [ ( "_", fallback ) ])
                |> String.join "\n\n"
           )


placeBody : Int -> String -> String
placeBody col body =
    if String.contains "\n" body then
        body

    else
        String.repeat col " " ++ body


renderBody : String -> List Parser.Pattern -> String
renderBody numericSel patterns =
    patterns
        |> List.filterMap (patternToString numericSel)
        |> (\parts ->
                if List.isEmpty parts then
                    "\"\""

                else
                    String.join " ++ " parts
           )


patternToString : String -> Parser.Pattern -> Maybe String
patternToString numericSel pattern =
    case pattern of
        Parser.Text text ->
            Just (quoteText text)

        Parser.Placeable (Parser.VariableReference varName) ->
            let
                rendered =
                    varName |> Case.toCamelCaseLower |> suffixVarName
            in
            if Case.toCamelCaseLower varName == numericSel then
                Just ("String.fromInt " ++ rendered)

            else
                Just rendered

        Parser.Placeable (Parser.Quoted text) ->
            Just (quoteText text)

        Parser.Placeable (Parser.TermReference term) ->
            Just (Case.toCamelCaseLower term)

        Parser.Placeable (Parser.MessageReference message) ->
            Just (Case.toCamelCaseLower message)

        _ ->
            Nothing


isDefault : Parser.Variant -> Bool
isDefault (Parser.Variant _ _ default) =
    default


hasNumberKey : Parser.Variant -> Bool
hasNumberKey (Parser.Variant key _ _) =
    case key of
        Parser.NumberKey _ ->
            True

        Parser.IdentKey _ ->
            False


keyString : Parser.VariantKey -> String
keyString key =
    case key of
        Parser.IdentKey k ->
            k

        Parser.NumberKey n ->
            n
