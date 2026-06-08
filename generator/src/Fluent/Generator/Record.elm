module Fluent.Generator.Record exposing (Record, annotation, assignment, fromAttributes, localizedAnnotation, localizedAssignment)

import Fluent.Parser as Parser
import String.Case as Case



-- TODO : Support more than just String as the value type


type Record
    = Record (List ( String, String ))


fromAttributes : List Parser.Attribute -> Record
fromAttributes attributes =
    Record (List.map (\(Parser.Attribute key value) -> ( key, value )) attributes)


annotation : Record -> String
annotation (Record entries) =
    let
        annotationEntry ( key, _ ) =
            Case.toCamelCaseLower key ++ " : " ++ "String"
    in
    "{ " ++ String.join ", " (List.map annotationEntry entries) ++ " }"


assignment : Record -> String
assignment (Record entries) =
    let
        valueEntry ( key, value ) =
            Case.toCamelCaseLower key ++ " = " ++ quoteText value
    in
    "{ " ++ String.join ", " (List.map valueEntry entries) ++ " }"


quoteText : String -> String
quoteText str =
    "\"" ++ str ++ "\""


localizedAnnotation : Record -> String
localizedAnnotation (Record entries) =
    let
        annotationEntry ( key, _ ) =
            Case.toCamelCaseLower key ++ " : Locale -> " ++ "String"
    in
    "{ " ++ String.join ", " (List.map annotationEntry entries) ++ " }"


localizedAssignment : String -> Record -> List String
localizedAssignment id (Record entries) =
    let
        valueEntry ( key, _ ) =
            Case.toCamelCaseLower key ++ " = \\locale -> locale." ++ id ++ "." ++ Case.toCamelCaseLower key
    in
    List.map valueEntry entries
        |> List.indexedMap
            (\i line ->
                if i == 0 then
                    "{ " ++ line

                else
                    ", " ++ line
            )
        |> (\lines -> lines ++ [ "}" ])
