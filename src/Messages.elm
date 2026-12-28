module Messages exposing (Messages, default, fromFlags, ofLoss, ofWin)

{-| What the game says at the end.
-}

import Json.Decode as Decode exposing (Decoder)


type alias Messages =
    { -- One for every number of guesses, from the first
      won : List String

    -- PAROLA stands for the word that had to be guessed
    , lost : String
    }


{-| The same messages are in static/styles.js.
-}
default : Messages
default =
    { won =
        [ "Alla prima! Incredibile"
        , "In due! Fantastico"
        , "In tre, che colpo!"
        , "In quattro, ben fatto"
        , "In cinque, ci sei"
        , "All’ultimo tentativo!"
        ]
    , lost = "Era PAROLA"
    }


ofWin : Messages -> Int -> String
ofWin messages guesses =
    List.drop (guesses - 1) messages.won
        |> List.head
        |> Maybe.withDefault ""


{-| The word is always there, also if the message leaves it out.
-}
ofLoss : Messages -> String -> String
ofLoss messages word =
    if String.contains "PAROLA" messages.lost then
        String.replace "PAROLA" word messages.lost

    else
        messages.lost ++ " Era " ++ word


{-| From the style made by `forElm` in static/styles.js, or the default ones.
-}
fromFlags : Decode.Value -> Messages
fromFlags value =
    Decode.decodeValue (Decode.field "messages" decoder) value
        |> Result.withDefault default


decoder : Decoder Messages
decoder =
    Decode.map2 Messages
        (Decode.field "won" (Decode.list Decode.string))
        (Decode.field "lost" Decode.string)
