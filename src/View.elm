module View exposing (challengeInputId, closeButtonId, importLinkId, openGameId, revealDuration, view)

import Calendar
import Element exposing (..)
import Element.Background as Background
import Element.Border as Border
import Element.Events as Ev
import Element.Font as Font
import Element.Region as Region
import Game exposing (Mode(..), Outcome(..))
import History
import Html exposing (Html)
import Html.Attributes
import Theme exposing (Look, Theme)
import Types exposing (Dialog(..), Model, Msg(..))
import View.Dialog
import View.Icon as Icon
import View.Ui as Ui
import Word exposing (MatchedChar(..))


closeButtonId : String
closeButtonId =
    View.Dialog.closeButtonId


challengeInputId : String
challengeInputId =
    View.Dialog.challengeInputId


importLinkId : String
importLinkId =
    View.Dialog.importLinkId


openGameId : String
openGameId =
    View.Dialog.openGameId



-- How long it takes to reveal a row of tiles, in milliseconds: one tile takes 360ms and
-- the next one starts after 170ms, see static/animations.css


revealDuration : Model -> Float
revealDuration model =
    let
        look =
            model.style.light.look
    in
    if look.reveal == "nessuna" then
        0

    else
        toFloat (170 * (Game.wordLength - 1) + 400) * 100 / toFloat (max 1 look.speed)


view : Model -> Html Msg
view model =
    let
        theme =
            if model.isDark then
                model.style.dark

            else
                model.style.light

        sizes =
            measure theme.look model
    in
    layoutWith
        { options =
            [ focusStyle
                { borderColor = Nothing, backgroundColor = Nothing, shadow = Nothing }
            ]
        }
        ([ width fill
         , height fill
         , Background.color theme.background
         , Font.color theme.ink
         , Font.size 17
         , Font.family
            [ Font.typeface theme.look.font
            , if theme.look.isSerif then
                Font.serif

              else
                Font.sansSerif
            ]
         , inFront (viewToast theme model)
         , inFront
            (case model.dialog of
                Just dialog ->
                    View.Dialog.view theme model dialog

                Nothing ->
                    none
            )
         ]
            ++ List.map htmlAttribute (Ui.texture theme.pageImage theme.look.pageImageSize)
        )
        (column
            [ width (fill |> maximum 520)
            , height (px model.height)
            , centerX
            , inertWhen (model.dialog /= Nothing)
            ]
            [ viewHeader theme model
            , viewSubtitle theme model
            , el [ width fill, height fill ] (viewGrid theme sizes model)
            , el
                [ width fill
                , height (px (3 * sizes.keyHeight + 2 * gap + 16))
                ]
                (viewBottom theme sizes model)
            ]
        )



-- While a dialog is open, what is behind it cannot be focused nor read aloud


inertWhen : Bool -> Attribute msg
inertWhen isInert =
    if isInert then
        htmlAttribute (Html.Attributes.attribute "inert" "")

    else
        htmlAttribute (Html.Attributes.classList [])



-- SIZES: tiles and keys are as big as the window allows


type alias Sizes =
    { tile : Int
    , keyWidth : Int
    , keyHeight : Int
    }



-- Between the keys: the one between the tiles is in the style


gap : Int
gap =
    6


headerHeight : Int
headerHeight =
    56


subtitleHeight : Int
subtitleHeight =
    32


measure : Look -> Model -> Sizes
measure look model =
    let
        available =
            min 520 model.width - 16

        keyHeight =
            clamp 40 56 (model.height // 12)

        boardHeight =
            model.height - headerHeight - subtitleHeight - (3 * keyHeight + 2 * gap + 16) - 24
    in
    { tile =
        min ((available - 16 - 4 * look.gap) // 5) ((boardHeight - 5 * look.gap) // 6)
            |> clamp 30 68
    , keyWidth = (available - 9 * gap) // 10
    , keyHeight = keyHeight
    }



-- HEADER


viewHeader : Theme -> Model -> Element Msg
viewHeader theme model =
    let
        -- The archive opens on the month of the game on the screen
        month =
            Calendar.monthOfDay
                (case model.mode of
                    Daily day ->
                        day

                    Custom _ ->
                        Calendar.today model.now
                )
    in
    row [ width fill, height (px headerHeight), paddingEach { left = 16, right = 8, top = 0, bottom = 0 } ]
        [ row [ Region.heading 1, Font.size 28, Ui.titleWeight theme, Font.letterSpacing -0.8 ]
            [ text "parl"
            , el [ Font.color theme.accent ] (text "elm")
            ]
        , row [ alignRight ]
            [ Ui.iconButton theme "Come si gioca" (Open Help) Icon.help
            , Ui.iconButton theme "Partite passate" (Open (Archive month Nothing)) Icon.calendar
            , Ui.iconButton theme "Statistiche" (Open Statistics) Icon.chart
            , Ui.iconButton theme "Sfida un amico" (Open (NewChallenge "")) Icon.send
            , Ui.iconButton theme "Aspetto" (Open Appearance) Icon.palette
            ]
        ]


viewSubtitle : Theme -> Model -> Element Msg
viewSubtitle theme model =
    let
        today =
            Calendar.today model.now

        -- On phones the link needs the space of the number
        isTight =
            model.mode /= Daily today && model.width < 460
    in
    row
        [ width fill
        , height (px subtitleHeight)
        , paddingXY 16 0
        , Font.size
            (if isTight then
                14

             else
                16
            )
        , Font.color theme.muted

        -- The date and the link do not fit next to each other in a wide font
        , if theme.look.isWide then
            Font.family [ Font.typeface "Jost", Font.sansSerif ]

          else
            Font.regular
        ]
        [ text
            (case model.mode of
                Daily day ->
                    if isTight then
                        Calendar.dayLabel day

                    else
                        Calendar.dayLabel day ++ ", n. " ++ String.fromInt day

                Custom _ ->
                    "La sfida di un amico"
            )
        , if model.mode == Daily today then
            none

          else
            Ui.button
                [ alignRight
                , Font.color theme.accent
                , Font.semiBold
                , Font.underline
                , paddingXY 0 6
                ]
                { onPress = Just (Play (Daily today)), label = text "Parola di oggi" }
        ]



-- BOARD


type Tile
    = Empty
    | Typed Char
    | Matched MatchedChar


matches : Model -> List (List MatchedChar)
matches model =
    History.guesses model.mode model.history
        |> List.map (Game.match (Game.solution model.mode))


viewGrid : Theme -> Sizes -> Model -> Element Msg
viewGrid theme sizes model =
    let
        played =
            matches model

        rows =
            (List.map (List.map Matched) played
                ++ [ padRight Game.wordLength Empty (List.map Typed (String.toList model.current)) ]
            )
                |> padRight Game.maxGuesses (List.repeat Game.wordLength Empty)
    in
    column [ centerX, centerY, spacing theme.look.gap ]
        (List.indexedMap (viewRow theme sizes model (List.length played)) rows)


padRight : Int -> a -> List a -> List a
padRight n filler list =
    List.take n (list ++ List.repeat n filler)


viewRow : Theme -> Sizes -> Model -> Int -> Int -> List Tile -> Element Msg
viewRow theme sizes model playedCount index tiles =
    let
        isRefused =
            index == playedCount && Maybe.map .isRefusal model.toast == Just True

        -- Two names for the same animation, so that it starts again every time
        shake =
            if not isRefused then
                []

            else if modBy 2 model.toastId == 0 then
                [ class ("refuse-" ++ theme.look.refuse ++ "-a") ]

            else
                [ class ("refuse-" ++ theme.look.refuse ++ "-b") ]

        isRevealing =
            model.revealing && index == playedCount - 1

        isWinner =
            not model.revealing && List.all isExact tiles

        motion =
            if isRevealing then
                Revealing

            else if isWinner then
                Celebrating

            else
                Still
    in
    row (spacing theme.look.gap :: shake)
        (List.indexedMap (viewTile theme sizes.tile motion) tiles)


type Motion
    = Still
    | Revealing
    | Celebrating


isExact : Tile -> Bool
isExact tile =
    case tile of
        Matched (Exact _) ->
            True

        _ ->
            False


viewTile : Theme -> Int -> Motion -> Int -> Tile -> Element Msg
viewTile theme side motion column tile =
    let
        size =
            { width = side, height = side }

        base =
            [ width (px side)
            , height (px side)
            , Font.size (side * theme.look.letter // 100)
            , Ui.letterWeight theme
            ]

        letter kind char =
            Ui.glyph theme size kind (text (Ui.letterCase theme (String.fromChar char)))

        inColumn =
            class ("col-" ++ String.fromInt column)
    in
    case tile of
        Empty ->
            el (base ++ Ui.block theme size Ui.Empty) none

        Typed char ->
            el (base ++ class ("typing-" ++ theme.look.typing) :: Ui.block theme size Ui.Typed)
                (letter Ui.Typed char)

        Matched matched ->
            let
                kind =
                    Ui.Solved matched
            in
            el
                (base
                    ++ Ui.block theme size kind
                    ++ [ role "img"
                       , Ui.label (String.fromChar (charOf matched) ++ ", " ++ Ui.status matched)
                       ]
                    ++ (case motion of
                            Revealing ->
                                [ class ("reveal-" ++ theme.look.reveal)
                                , inColumn

                                -- The letter as it was typed, until the animation takes it away
                                , inFront
                                    (el (base ++ class "face" :: Ui.block theme size Ui.Typed)
                                        (letter Ui.Typed (charOf matched))
                                    )
                                ]

                            Celebrating ->
                                [ class ("win-" ++ theme.look.win), inColumn ]

                            Still ->
                                []
                       )
                )
                (letter kind (charOf matched))


charOf : MatchedChar -> Char
charOf matched =
    case matched of
        Missing c ->
            c

        Exact c ->
            c

        Present c ->
            c

        Unknown c ->
            c



-- BOTTOM: the keyboard, or the result once the game is over


viewBottom : Theme -> Sizes -> Model -> Element Msg
viewBottom theme sizes model =
    let
        result =
            Game.outcome (Game.solution model.mode) (History.guesses model.mode model.history)
    in
    if result == Playing || model.revealing then
        viewKeyboard theme sizes model

    else
        viewResult theme model result


viewResult : Theme -> Model -> Outcome -> Element Msg
viewResult theme model result =
    let
        today =
            Calendar.today model.now

        secret =
            Game.solution model.mode
    in
    column [ centerX, spacing 14, class "rise", Region.announce ]
        [ paragraph [ Font.center, Font.size 26, Ui.letterWeight theme ]
            [ text
                (case result of
                    Won n ->
                        praise n

                    _ ->
                        "Era " ++ secret
                )
            ]
        , row [ centerX, spacing 10 ]
            [ Ui.primaryButton theme { onPress = Just ShareResult, label = "Condividi" }
            , if model.mode == Daily today then
                Ui.secondaryButton theme
                    { onPress = Just (Open (Archive (Calendar.monthOfDay today) Nothing))
                    , label = "Partite passate"
                    }

              else
                Ui.secondaryButton theme
                    { onPress = Just (Play (Daily today)), label = "Parola di oggi" }
            ]
        , if model.mode == Daily today then
            el
                [ centerX
                , Font.size 16
                , Font.color theme.muted
                , class "tabular"

                -- Not to be read aloud every second
                , htmlAttribute (Html.Attributes.attribute "aria-live" "off")
                ]
                (text ("Prossima parola tra " ++ Calendar.countdown model.now))

          else
            none
        ]


praise : Int -> String
praise guesses =
    case guesses of
        1 ->
            "Alla prima! Incredibile"

        2 ->
            "In due! Fantastico"

        3 ->
            "In tre, che colpo!"

        4 ->
            "In quattro, ben fatto"

        5 ->
            "In cinque, ci sei"

        _ ->
            "All’ultimo tentativo!"



-- KEYBOARD


type Key
    = Letter Char
    | EnterKey
    | BackspaceKey


viewKeyboard : Theme -> Sizes -> Model -> Element Msg
viewKeyboard theme sizes model =
    let
        played =
            matches model

        -- Do not give away the colors of the tiles still to be flipped
        known =
            if model.revealing then
                List.take (List.length played - 1) played

            else
                played

        letters =
            String.toList >> List.map Letter

        viewKeys keys =
            row [ spacing gap, centerX ] (List.map (viewKey theme sizes known) keys)
    in
    column [ centerX, spacing gap ]
        [ viewKeys (letters "QWERTYUIOP")
        , viewKeys (letters "ASDFGHJKL")
        , viewKeys (EnterKey :: letters "ZXCVBNM" ++ [ BackspaceKey ])
        ]


viewKey : Theme -> Sizes -> List (List MatchedChar) -> Key -> Element Msg
viewKey theme sizes known key =
    let
        wide =
            sizes.keyWidth + (sizes.keyWidth + gap) // 2

        make keyWidth msg name kind content =
            let
                size =
                    { width = keyWidth, height = sizes.keyHeight }
            in
            el
                ([ width (px keyWidth)
                 , height (px sizes.keyHeight)
                 , Font.size (min 21 (19 * theme.look.letter // 54))
                 , Ui.keyWeight theme
                 , pointer
                 , role "button"
                 , Ui.label name
                 , class "key"
                 , Ev.onClick msg
                 ]
                    ++ Ui.block theme size kind
                )
                (Ui.glyph theme size kind content)
    in
    case key of
        Letter char ->
            let
                matched =
                    Game.keyStatus known char

                name =
                    case matched of
                        Unknown _ ->
                            String.fromChar char

                        _ ->
                            String.fromChar char ++ ", " ++ Ui.status matched
            in
            make sizes.keyWidth
                (KeyPressed char)
                name
                (Ui.Solved matched)
                (text (Ui.letterCase theme (String.fromChar char)))

        EnterKey ->
            make wide
                Confirm
                "Invio"
                Ui.Action
                (el
                    [ Font.size
                        (if theme.look.isWide then
                            9

                         else
                            clamp 12 14 (wide // 4)
                        )
                    ]
                    (text (Ui.letterCase theme "INVIO"))
                )

        BackspaceKey ->
            make wide
                Backspace
                "Cancella"
                (Ui.Solved (Unknown ' '))
                Icon.backspace



-- TOAST


viewToast : Theme -> Model -> Element Msg
viewToast theme model =
    el
        [ centerX
        , moveDown (toFloat (headerHeight + subtitleHeight - 4))
        , Region.announceUrgently
        , style "pointer-events" "none"
        , style "z-index" "30"
        ]
        (case model.toast of
            Just toast ->
                el
                    [ Background.color theme.ink
                    , Font.color theme.background
                    , Font.semiBold
                    , Font.size 16
                    , paddingXY 18 12
                    , Border.rounded (min 22 theme.look.round)
                    , class "rise"
                    ]
                    (text toast.text)

            Nothing ->
                none
        )



-- HELPERS


class : String -> Attribute msg
class name =
    htmlAttribute (Html.Attributes.class name)


style : String -> String -> Attribute msg
style name value =
    htmlAttribute (Html.Attributes.style name value)


role : String -> Attribute msg
role name =
    htmlAttribute (Html.Attributes.attribute "role" name)
