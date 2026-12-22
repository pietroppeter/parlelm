module Sharing exposing (Sharing, default, fromFlags)

{-| How the result of a game is written when it is shared.
-}

import Json.Decode as Decode exposing (Decoder)


type alias Sharing =
    { exact : String
    , present : String
    , missing : String
    , hasLink : Bool
    }


{-| The same emoji are in static/styles.js, in the style "oggi".
-}
default : Sharing
default =
    { exact = "🟣", present = "🟡", missing = "⚫", hasLink = True }


{-| From the style made by `forElm` in static/styles.js, or the default one.
-}
fromFlags : Decode.Value -> Sharing
fromFlags value =
    Decode.decodeValue (Decode.field "sharing" decoder) value
        |> Result.withDefault default


decoder : Decoder Sharing
decoder =
    let
        emoji index =
            Decode.field "emoji" (Decode.index index Decode.string)
    in
    Decode.map4 Sharing
        (emoji 0)
        (emoji 1)
        (emoji 2)
        (Decode.field "hasLink" Decode.bool)
