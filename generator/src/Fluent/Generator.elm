module Fluent.Generator exposing (Locale, interface, locale, toString)

import Fluent.Generator.Function as Function exposing (Function)
import Fluent.Generator.Record as Record exposing (Record)
import Fluent.Parser as Parser
import String.Case as Case


type Locale
    = Locale
        { output : String
        , entries : List Entry
        }


type alias Entry =
    ( String, EntryType )


type EntryType
    = Function Function
    | Attributes Record


locale : String -> List Parser.Expression -> Locale
locale output entries =
    Locale
        { output = output
        , entries = List.filterMap (generateEntry (langCode output)) entries
        }


interface : String -> Locale -> String
interface output (Locale { entries }) =
    let
        toExpose =
            entries
                |> List.map
                    (\( id, _ ) ->
                        Case.toCamelCaseLower id
                    )
                |> String.join ", "
    in
    [ "module " ++ outputToModuleName output ++ " exposing (Locale, " ++ toExpose ++ ")"
    , localeTypeAlias entries
    , translateFunctions entries
    ]
        |> String.join "\n\n\n"


generateEntry : String -> Parser.Expression -> Maybe Entry
generateEntry lang parserEntry =
    case parserEntry of
        Parser.Term id patterns_ _ ->
            Just ( id, Function <| Function.fromPatterns lang id patterns_ )

        Parser.Message id patterns_ ->
            Just ( id, Function <| Function.fromPatterns lang id patterns_ )

        Parser.MessageWithAttributes id attrs ->
            Just ( id, Attributes <| Record.fromAttributes attrs )

        Parser.Comment _ ->
            Nothing


toString : Locale -> ( String, String )
toString (Locale { output, entries }) =
    let
        helpers =
            helperFunctions entries

        moduleLine =
            "module " ++ outputToModuleName output ++ " exposing (locale)"

        parts =
            if String.contains "Plural." helpers then
                [ moduleLine
                , "import Fluent.Plural as Plural"
                , localeImplementation entries
                , helpers
                ]

            else
                [ moduleLine
                , localeImplementation entries
                , helpers
                ]
    in
    ( output, String.join "\n\n\n" parts )


localeImplementation : List Entry -> String
localeImplementation entries =
    [ "locale :"
    , "\n"
    , entriesRecordAnnotation entries
    , "\n"
    , "locale = "
    , "\n"
    , entriesRecordAssignment entries
    ]
        |> String.join ""


localeTypeAlias : List Entry -> String
localeTypeAlias entries =
    [ "type alias Locale ="
    , "\n"
    , entriesRecordAnnotation entries
    ]
        |> String.join ""


tabs : Int -> String
tabs n =
    String.repeat n "    "


helperFunctions : List Entry -> String
helperFunctions entries =
    entries
        |> List.filterMap
            (\( _, type_ ) ->
                case type_ of
                    Function fn ->
                        Just <| Function.declaration fn

                    _ ->
                        Nothing
            )
        |> String.join "\n\n\n"


entriesRecordAnnotation : List Entry -> String
entriesRecordAnnotation =
    entriesAsRecord Annotation


entriesRecordAssignment : List Entry -> String
entriesRecordAssignment =
    entriesAsRecord Assignment


type RecordSyntax
    = Annotation
    | Assignment


entriesAsRecord : RecordSyntax -> List Entry -> String
entriesAsRecord syntax entries =
    let
        recordSyntax =
            case syntax of
                Annotation ->
                    " : "

                Assignment ->
                    " = "

        recordSyntaxRight entryType =
            case ( syntax, entryType ) of
                ( Annotation, Function fn ) ->
                    Function.annotation fn

                ( Annotation, Attributes record ) ->
                    Record.annotation record

                ( Assignment, Function fn ) ->
                    Function.assignment fn

                ( Assignment, Attributes record ) ->
                    Record.assignment record
    in
    entries
        |> List.map
            (\entry ->
                case entry of
                    ( id, entryType ) ->
                        Case.toCamelCaseLower id ++ recordSyntax ++ recordSyntaxRight entryType
            )
        |> List.indexedMap
            (\index signature ->
                if index == 0 then
                    tabs 1 ++ "{ " ++ signature

                else
                    tabs 1 ++ ", " ++ signature
            )
        |> (\signatures -> signatures ++ [ tabs 1 ++ "}" ])
        |> String.join "\n"


outputToModuleName : String -> String
outputToModuleName output =
    (if String.endsWith ".elm" output then
        String.dropRight 4 output

     else
        output
    )
        |> String.split "/"
        |> List.map Case.toCamelCaseUpper
        |> String.join "."


langCode : String -> String
langCode output =
    (if String.endsWith ".elm" output then
        String.dropRight 4 output

     else
        output
    )
        |> String.split "/"
        |> List.reverse
        |> List.head
        |> Maybe.withDefault output
        |> String.toLower
        |> nameToCode


nameToCode : String -> String
nameToCode name =
    case name of
        "english" ->
            "en"

        "spanish" ->
            "es"

        _ ->
            name


translateFunctions : List Entry -> String
translateFunctions entries =
    entries
        |> List.map
            (\( id, entryType ) ->
                case entryType of
                    Function fn ->
                        let
                            fnName =
                                Case.toCamelCaseLower id
                        in
                        [ fnName ++ " : " ++ String.join " -> " ([ Function.argsAnnotation fn, "Locale -> String" ] |> List.filter (String.isEmpty >> not))
                        , fnName ++ Function.params fn ++ " locale ="
                        , tabs 1 ++ "locale." ++ fnName ++ Function.params fn
                        ]
                            |> String.join "\n"

                    Attributes record ->
                        (Case.toCamelCaseLower id
                            ++ " : "
                            ++ Record.localizedAnnotation record
                        )
                            :: (Case.toCamelCaseLower id ++ " =")
                            :: (Record.localizedAssignment (Case.toCamelCaseLower id) record
                                    |> List.map (\line -> tabs 1 ++ line)
                               )
                            |> String.join "\n"
            )
        |> String.join "\n\n\n"
