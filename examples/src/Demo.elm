module Demo exposing (combined, gendered, greeting, main, personalized, pluralized)

import Fluent
import Locale
import Locale.English as English


greeting : String
greeting =
    Locale.hello English.locale


personalized : String
personalized =
    Locale.helloHuman "Harry" English.locale


combined : String
combined =
    Fluent.concat ' ' [ Locale.hello, Locale.kitten ] English.locale


pluralized : String
pluralized =
    Locale.emails 3 English.locale


gendered : String
gendered =
    Locale.gender "female" English.locale


main : Program () () ()
main =
    Platform.worker
        { init = \_ -> ( (), Cmd.none )
        , update = \_ _ -> ( (), Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
