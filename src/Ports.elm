port module Ports exposing
    ( hashChanged
    , historyChanged
    , saveHistory
    , saveTheme
    , setHash
    , share
    , shared
    )

import Json.Encode exposing (Value)


port saveHistory : Value -> Cmd msg


port saveTheme : String -> Cmd msg


port share : String -> Cmd msg


port setHash : String -> Cmd msg



-- "copied", "shared", "cancelled" or "failed"


port shared : (String -> msg) -> Sub msg


port hashChanged : (String -> msg) -> Sub msg



-- The history has been updated by another tab


port historyChanged : (Value -> msg) -> Sub msg
