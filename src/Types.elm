module Types exposing (Dialog(..), Model, Msg(..), Toast)

import Calendar
import Game exposing (Mode)
import History exposing (History)
import Json.Decode
import Messages exposing (Messages)
import Sharing exposing (Sharing)
import Theme
import Time


type alias Model =
    { now : Time.Posix
    , width : Int
    , height : Int
    , baseUrl : String
    , isDark : Bool
    , style : Theme.Style

    -- The style as it is written in the address, or an empty string
    , styleQuery : String
    , sharing : Sharing
    , messages : Messages
    , history : History
    , mode : Mode
    , current : String

    -- True while the tiles of the last guess are being flipped
    , revealing : Bool
    , dialog : Maybe Dialog
    , toast : Maybe Toast

    -- Counts the toasts, so that an old timer does not close a newer toast
    , toastId : Int
    }


type alias Toast =
    { text : String

    -- Whether the current guess has been refused
    , isRefusal : Bool
    }


type Dialog
    = Help
      -- The month on the calendar, and the day chosen among the ones that are over
    | Archive Calendar.Month (Maybe Int)
    | Statistics
    | ImportStatistics String
    | NewChallenge String
    | Appearance


type Msg
    = KeyPressed Char
    | Backspace
    | Confirm
    | RevealDone
    | Tick Time.Posix
    | Resized Int Int
    | WakeUp
    | HashChanged String
    | HistoryChanged Json.Decode.Value
    | Play Mode
    | Replay Int
    | Open Dialog
    | CloseDialog
    | SetTheme { isDark : Bool }
    | ChallengeTyped String
    | ShareChallenge String
    | StatisticsPasted String
    | Import History.Imported
    | ShareResult
    | Shared String
    | ToastExpired Int
    | NoOp
