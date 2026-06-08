port module Main exposing (main)

import Fluent


port writeFiles : List ( String, String ) -> Cmd msg


type alias Flags =
    { locales : List { output : String, content : String }
    , interfaceOutput : String
    }


main : Program Flags () ()
main =
    Platform.worker
        { init = init
        , update = \_ _ -> ( (), Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


init : Flags -> ( (), Cmd msg )
init { locales, interfaceOutput } =
    case locales of
        [] ->
            ( ()
            , Cmd.none
            )

        locale :: _ ->
            ( ()
            , locales
                |> List.map (\{ output, content } -> Fluent.generate output content)
                |> combine
                |> Result.map
                    (\localized ->
                        locale
                            |> (\{ content } ->
                                    Fluent.interface interfaceOutput content
                                        |> Result.map List.singleton
                                        |> Result.withDefault []
                               )
                            |> List.append localized
                    )
                |> Result.map writeFiles
                |> Result.withDefault Cmd.none
            )


combine : List (Result error a) -> Result error (List a)
combine list =
    case list of
        [] ->
            Ok []

        result :: results ->
            Result.map2
                (\value values ->
                    value :: values
                )
                result
                (combine results)
