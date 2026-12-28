module Main exposing (main)

import Browser
import Browser.Dom
import Browser.Events
import Calendar
import Challenge
import Game exposing (Mode(..), Outcome(..))
import History
import Json.Decode as Decode
import Messages
import Ports
import Process
import Sharing
import Task
import Theme
import Time
import Types exposing (Dialog(..), Model, Msg(..))
import Validate exposing (isParola)
import View


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = View.view
        , subscriptions = subscriptions
        }


type alias Flags =
    { now : Int
    , width : Int
    , height : Int
    , baseUrl : String
    , hash : String
    , isDark : Bool
    , style : Decode.Value
    , styleQuery : String
    , history : Decode.Value
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        now =
            Time.millisToPosix flags.now

        history =
            Decode.decodeValue History.decoder flags.history
                |> Result.withDefault History.empty

        model =
            { now = now
            , width = flags.width
            , height = flags.height
            , baseUrl = flags.baseUrl
            , isDark = flags.isDark
            , style = Theme.fromFlags flags.style
            , styleQuery = flags.styleQuery
            , sharing = Sharing.fromFlags flags.style
            , messages = Messages.fromFlags flags.style
            , history = history
            , mode = Daily (Calendar.today now)
            , current = ""
            , revealing = False
            , dialog = Nothing
            , toast = Nothing
            , toastId = 0
            }

        ( routed, routeCmd ) =
            followHash flags.hash model
    in
    if history.helpSeen then
        ( routed, routeCmd )

    else
        let
            ( withHelp, helpCmd ) =
                openDialog Help routed
        in
        ( withHelp, Cmd.batch [ routeCmd, helpCmd ] )



--- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        KeyPressed c ->
            if isPlaying model && String.length model.current < Game.wordLength then
                ( { model | current = model.current ++ String.fromChar (Char.toUpper c) }
                , Cmd.none
                )

            else
                ( model, Cmd.none )

        Backspace ->
            ( { model | current = String.dropRight 1 model.current }, Cmd.none )

        Confirm ->
            if not (isPlaying model) || model.revealing then
                ( model, Cmd.none )

            else if String.length model.current < Game.wordLength then
                refuse "Servono cinque lettere" model

            else if not (isParola model.current) then
                refuse (model.current ++ " non è nel dizionario") model

            else
                confirmGuess model

        RevealDone ->
            ( { model | revealing = False }, Cmd.none )

        Tick now ->
            ( tick now model, Cmd.none )

        Resized width height ->
            ( { model | width = width, height = height }, Cmd.none )

        WakeUp ->
            ( model, Task.perform Tick Time.now )

        HashChanged hash ->
            followHash hash { model | dialog = Nothing }

        HistoryChanged value ->
            case Decode.decodeValue History.decoder value of
                Ok history ->
                    ( { model | history = history }, Cmd.none )

                Err _ ->
                    ( model, Cmd.none )

        Play mode ->
            ( play mode model, Ports.setHash (hashOf model mode) )

        Replay day ->
            let
                history =
                    History.reset day model.history

                mode =
                    Daily day
            in
            ( play mode { model | history = history }
            , Cmd.batch
                [ Ports.saveHistory (History.encode history)
                , Ports.setHash (hashOf model mode)
                ]
            )

        Open dialog ->
            openDialog dialog model

        CloseDialog ->
            closeDialog model

        SetTheme { isDark } ->
            ( { model | isDark = isDark, dialog = Nothing }
            , Ports.saveTheme
                (if isDark then
                    "dark"

                 else
                    "light"
                )
            )

        ChallengeTyped text ->
            ( { model
                | dialog =
                    String.toUpper text
                        |> String.filter Char.isUpper
                        |> String.left Game.wordLength
                        |> NewChallenge
                        |> Just
              }
            , Cmd.none
            )

        ShareChallenge word ->
            ( model
            , if isParola word then
                Ports.share
                    ("Ti sfido a Parlelm! Indovina la mia parola:\n"
                        ++ Challenge.url model.baseUrl word
                    )

              else
                Cmd.none
            )

        StatisticsPasted text ->
            ( { model | dialog = Just (ImportStatistics text) }, Cmd.none )

        Import imported ->
            let
                history =
                    History.import_ imported model.history

                ( withStatistics, focusCmd ) =
                    openDialog Statistics { model | history = history }
            in
            ( withStatistics
            , Cmd.batch [ Ports.saveHistory (History.encode history), focusCmd ]
            )

        ShareResult ->
            ( model
            , Ports.share
                (Game.shareText
                    { baseUrl = model.baseUrl, today = Calendar.today model.now, sharing = model.sharing }
                    model.mode
                    (History.guesses model.mode model.history)
                )
            )

        Shared "copied" ->
            showToast "Copiato, ora puoi incollarlo" model

        Shared "failed" ->
            showToast "Non riesco a copiare" model

        Shared _ ->
            ( model, Cmd.none )

        ToastExpired id ->
            if id == model.toastId then
                ( { model | toast = Nothing }, Cmd.none )

            else
                ( model, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


isPlaying : Model -> Bool
isPlaying model =
    Game.outcome (Game.solution model.mode) (History.guesses model.mode model.history)
        == Playing


confirmGuess : Model -> ( Model, Cmd Msg )
confirmGuess model =
    let
        history =
            History.addGuess { today = Calendar.today model.now }
                model.mode
                model.current
                model.history
    in
    ( { model | history = history, current = "", revealing = True, toast = Nothing }
    , Cmd.batch
        [ Ports.saveHistory (History.encode history)
        , Process.sleep (View.revealDuration model)
            |> Task.perform (\_ -> RevealDone)
        ]
    )



-- When a new day comes, move on to the new word, unless there is a game going on.


tick : Time.Posix -> Model -> Model
tick now model =
    let
        oldToday =
            Calendar.today model.now

        newToday =
            Calendar.today now

        isUnderway =
            isPlaying model
                && (model.current /= "" || History.guesses model.mode model.history /= [])
    in
    if newToday /= oldToday && model.mode == Daily oldToday && not isUnderway then
        play (Daily newToday) { model | now = now }

    else
        { model | now = now }


play : Mode -> Model -> Model
play mode model =
    { model | mode = mode, current = "", revealing = False, dialog = Nothing }


showToast : String -> Model -> ( Model, Cmd Msg )
showToast text model =
    toastWith { text = text, isRefusal = False } model


refuse : String -> Model -> ( Model, Cmd Msg )
refuse text model =
    toastWith { text = text, isRefusal = True } model


toastWith : Types.Toast -> Model -> ( Model, Cmd Msg )
toastWith toast model =
    let
        id =
            model.toastId + 1
    in
    ( { model | toast = Just toast, toastId = id }
    , Process.sleep 2200 |> Task.perform (\_ -> ToastExpired id)
    )


openDialog : Dialog -> Model -> ( Model, Cmd Msg )
openDialog dialog model =
    ( { model | dialog = Just dialog }
    , Browser.Dom.focus
        (case dialog of
            NewChallenge _ ->
                View.challengeInputId

            ImportStatistics _ ->
                View.importLinkId

            Archive _ (Just _) ->
                View.openGameId

            _ ->
                View.closeButtonId
        )
        |> Task.attempt (\_ -> NoOp)
    )


closeDialog : Model -> ( Model, Cmd Msg )
closeDialog model =
    let
        history =
            model.history

        seen =
            { history | helpSeen = True }
    in
    ( { model | dialog = Nothing, history = seen }
    , if history.helpSeen then
        Cmd.none

      else
        Ports.saveHistory (History.encode seen)
    )



-- LINKS: #giorno=123 is a past day, #sfida=abcde is a custom game


followHash : String -> Model -> ( Model, Cmd Msg )
followHash hash model =
    let
        today =
            Calendar.today model.now

        wrongLink =
            showToast "Questo link non è valido" (play (Daily today) model)
    in
    case String.split "=" hash of
        [ "#giorno", number ] ->
            case String.toInt number of
                Just day ->
                    if day >= 0 && day <= today then
                        ( play (Daily day) model, Cmd.none )

                    else
                        wrongLink

                Nothing ->
                    wrongLink

        [ "#sfida", code ] ->
            case Challenge.decode code of
                Just word ->
                    if isParola word then
                        ( play (Custom word) model, Cmd.none )

                    else
                        wrongLink

                Nothing ->
                    wrongLink

        _ ->
            ( play (Daily today) model, Cmd.none )


hashOf : Model -> Mode -> String
hashOf model mode =
    case mode of
        Daily day ->
            if day == Calendar.today model.now then
                ""

            else
                "#giorno=" ++ String.fromInt day

        Custom word ->
            "#sfida=" ++ Challenge.encode word



--- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Browser.Events.onKeyDown
            (if model.dialog == Nothing then
                keyDecoder

             else
                escapeDecoder
            )
        , Browser.Events.onResize Resized
        , Browser.Events.onVisibilityChange (\_ -> WakeUp)
        , Time.every 1000 Tick
        , Ports.hashChanged HashChanged
        , Ports.historyChanged HistoryChanged
        , Ports.shared Shared
        ]


escapeDecoder : Decode.Decoder Msg
escapeDecoder =
    Decode.field "key" Decode.string
        |> Decode.andThen
            (\key ->
                if key == "Escape" then
                    Decode.succeed CloseDialog

                else
                    Decode.fail "Not for us"
            )



-- Only Enter, Backspace and plain letters are valid. Shortcuts such as Ctrl+C are
-- left to the browser, and so is Enter when it is pressing a focused button.


keyDecoder : Decode.Decoder Msg
keyDecoder =
    Decode.map3 (\key isShortcut role -> ( key, isShortcut, role ))
        (Decode.field "key" Decode.string)
        (Decode.map3 (\ctrl alt meta -> ctrl || alt || meta)
            (Decode.field "ctrlKey" Decode.bool)
            (Decode.field "altKey" Decode.bool)
            (Decode.field "metaKey" Decode.bool)
        )
        (Decode.maybe (Decode.at [ "target", "attributes", "role", "value" ] Decode.string))
        |> Decode.andThen
            (\( key, isShortcut, role ) ->
                if isShortcut then
                    Decode.fail "A shortcut"

                else
                    decodeKey key (role == Just "button")
            )


decodeKey : String -> Bool -> Decode.Decoder Msg
decodeKey key onButton =
    case ( key, onButton ) of
        ( "Enter", False ) ->
            Decode.succeed Confirm

        ( "Backspace", _ ) ->
            Decode.succeed Backspace

        _ ->
            case String.uncons key of
                Just ( ch, "" ) ->
                    if Char.isAlpha ch then
                        Decode.succeed (KeyPressed ch)

                    else
                        Decode.fail "Not alpha"

                _ ->
                    Decode.fail "Another control"
