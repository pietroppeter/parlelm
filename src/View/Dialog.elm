module View.Dialog exposing (challengeInputId, closeButtonId, importLinkId, openGameId, view)

import Calendar
import Element exposing (..)
import Element.Background as Background
import Element.Border as Border
import Element.Events as Ev
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Game exposing (Mode(..), Outcome(..))
import History
import Html
import Html.Attributes
import Html.Events
import Json.Decode as Decode
import Theme exposing (Theme)
import Types exposing (Dialog(..), Model, Msg(..))
import Validate exposing (isParola)
import View.Icon as Icon
import View.Ui as Ui
import Word exposing (MatchedChar(..))


closeButtonId : String
closeButtonId =
    "close-dialog"


challengeInputId : String
challengeInputId =
    "challenge-word"


importLinkId : String
importLinkId =
    "parle-statistics"


openGameId : String
openGameId =
    "open-game"


view : Theme -> Model -> Dialog -> Element Msg
view theme model dialog =
    case dialog of
        Help ->
            viewWindow theme "Come si gioca" (viewHelp theme)

        Archive month chosen ->
            viewWindow theme "Partite passate" (viewArchive theme model month chosen)

        Statistics ->
            viewWindow theme "Statistiche" (viewStatistics theme model)

        ImportStatistics pasted ->
            viewWindow theme "Statistiche di Parle" (viewImport theme model pasted)

        NewChallenge word ->
            viewWindow theme "Sfida un amico" (viewChallenge theme word)

        Appearance ->
            viewAppearance theme model


viewWindow : Theme -> String -> Element Msg -> Element Msg
viewWindow theme title content =
    el
        [ width fill
        , height fill
        , scrollbarY
        , paddingXY 12 24
        , behindContent (viewBackdrop [ Background.color theme.backdrop ])
        ]
        (column
            [ width (fill |> maximum 420)
            , centerX
            , centerY
            , padding 24
            , spacing 20
            , Background.color theme.surface
            , Border.rounded (theme.look.round * 7 // 6)
            , attribute "role" "dialog"
            , attribute "aria-modal" "true"
            , Ui.label title
            , htmlAttribute (Html.Attributes.class "rise")
            ]
            [ row [ width fill ]
                [ el [ Region.heading 2, Font.size 24, Font.bold ] (text title)
                , el [ alignRight, moveRight 8 ] <|
                    Ui.button
                        [ width (px 40)
                        , height (px 40)
                        , Border.rounded 20
                        , mouseOver [ Background.color theme.typed ]
                        , Ui.label "Chiudi"
                        , htmlAttribute (Html.Attributes.id closeButtonId)
                        ]
                        { onPress = Just CloseDialog
                        , label = el [ centerX, centerY ] Icon.close
                        }
                ]
            , content
            ]
        )


viewBackdrop : List (Attribute Msg) -> Element Msg
viewBackdrop attrs =
    el (width fill :: height fill :: Ev.onClick CloseDialog :: attrs) none


{-| A menu below its button, at the right of the header.
-}
viewAppearance : Theme -> Model -> Element Msg
viewAppearance theme model =
    let
        item =
            [ width fill
            , height (px 48)
            , paddingXY 16 0
            , mouseOver [ Background.color theme.typed ]
            ]

        content icon name isChosen =
            row [ width fill, centerY, spacing 12 ]
                [ el [] icon
                , text name
                , if isChosen then
                    el [ alignRight, Font.color theme.accent ] Icon.check

                  else
                    none
                ]

        themeItem attrs icon name isDark =
            Ui.button
                (attribute "aria-pressed"
                    (if isDark == model.isDark then
                        "true"

                     else
                        "false"
                    )
                    :: attrs
                    ++ item
                )
                { onPress = Just (SetTheme { isDark = isDark })
                , label = content icon name (isDark == model.isDark)
                }
    in
    el [ width fill, height fill, behindContent (viewBackdrop []) ]
        (el
            [ width (fill |> maximum 520), centerX, paddingEach { top = 54, right = 8, bottom = 0, left = 8 } ]
            (column
                [ width (px 232)
                , alignRight
                , paddingXY 0 8
                , Background.color theme.surface
                , Border.rounded (theme.look.round * 2 // 3)
                , Border.width 2
                , Border.color theme.line
                , clip
                , attribute "role" "dialog"
                , attribute "aria-modal" "true"
                , Ui.label "Aspetto"
                , htmlAttribute (Html.Attributes.class "rise")
                ]
                [ themeItem [ htmlAttribute (Html.Attributes.id closeButtonId) ] Icon.sun "Chiaro" False
                , themeItem [] Icon.moon "Scuro" True
                , el [ width fill, height (px 2), Background.color theme.line ] none
                , link item
                    { url = styleUrl model
                    , label = content Icon.palette "Scegli uno stile" False
                    }
                ]
            )
        )


{-| The style editor, open on the style of the game.
-}
styleUrl : Model -> String
styleUrl model =
    "stile/?"
        ++ (if model.styleQuery == "" then
                ""

            else
                model.styleQuery ++ "&"
           )
        ++ (if model.isDark then
                "tema=scuro"

            else
                "tema=chiaro"
           )


attribute : String -> String -> Attribute msg
attribute name value =
    htmlAttribute (Html.Attributes.attribute name value)


square : Int -> { width : Int, height : Int }
square side =
    { width = side, height = side }


prose : List (Attribute msg) -> String -> Element msg
prose attrs content =
    paragraph (spacing 6 :: attrs) [ text content ]



-- HELP


viewHelp : Theme -> Element Msg
viewHelp theme =
    let
        example matched char meaning =
            row [ spacing 14, width fill ]
                [ el
                    ([ width (px 48), height (px 48), Font.size (48 * theme.look.letter // 100), Ui.letterWeight theme ]
                        ++ Ui.block theme (square 48) (Ui.Solved matched)
                    )
                    (Ui.glyph theme (square 48) (Ui.Solved matched) (text (Ui.letterCase theme (String.fromChar char))))
                , prose [ width fill ] meaning
                ]
    in
    column [ spacing 18, width fill ]
        [ prose [] "Indovina la parola del giorno: cinque lettere, sei tentativi. Dopo ogni tentativo la forma e il colore delle caselle ti dicono quanto ci sei vicino."
        , column [ spacing 10, width fill ]
            [ example (Exact 'P') 'P' "La lettera c’è ed è al posto giusto."
            , example (Present 'A') 'A' "La lettera c’è, ma in un altro posto."
            , example (Missing 'R') 'R' "La lettera non c’è."
            ]
        , prose [ Font.color theme.muted, Font.size 16 ]
            "La parola cambia a mezzanotte, ora solare italiana, ed è la stessa per tutti."
        , el [ centerX ] <|
            Ui.primaryButton theme { onPress = Just CloseDialog, label = "Gioca" }
        ]



-- ARCHIVE


viewArchive : Theme -> Model -> Calendar.Month -> Maybe Int -> Element Msg
viewArchive theme model month chosen =
    let
        today =
            Calendar.today model.now

        arrow isEnabled name target icon =
            if isEnabled then
                Ui.iconButton theme name (Open (Archive target Nothing)) icon

            else
                el [ width (px 40), height (px 40) ] none

        weekday name =
            el [ width fill, Font.center, Font.size 14, Font.color theme.muted ] (text name)
    in
    column [ spacing 14, width fill ]
        [ row [ width fill ]
            [ arrow (month /= Calendar.monthOfDay 0) "Mese precedente" (Calendar.previousMonth month) Icon.left
            , el [ centerX, Font.semiBold, Region.announce ] (text (Calendar.monthLabel month))
            , arrow (month /= Calendar.monthOfDay today) "Mese successivo" (Calendar.nextMonth month) Icon.right
            ]
        , row [ width fill ] (List.map weekday [ "L", "M", "M", "G", "V", "S", "D" ])
        , column [ width fill, spacing 6 ]
            (List.map
                (\week -> row [ width fill ] (List.map (viewDay theme model today month chosen) week))
                (Calendar.monthWeeks month)
            )
        , wrappedRow [ centerX, spacing 16, Font.size 15, Font.color theme.muted ]
            [ legend theme (Exact ' ') "vinta"
            , legend theme (Missing ' ') "persa"
            , legend theme (Present ' ') "in corso"
            ]
        , case chosen of
            Just day ->
                viewChosen theme model day

            Nothing ->
                none
        ]


{-| The game of a day already played: to look at it, or to play it again.
-}
viewChosen : Theme -> Model -> Int -> Element Msg
viewChosen theme model day =
    let
        ( result, open, again ) =
            case History.outcomeOfDay day model.history of
                Just (Won n) ->
                    ( "vinta\u{00A0}in\u{00A0}" ++ String.fromInt n, "Guarda", "Rigioca" )

                Just Lost ->
                    ( "persa", "Guarda", "Rigioca" )

                _ ->
                    ( "in corso", "Continua", "Ricomincia" )
    in
    column
        [ width fill
        , spacing 12
        , paddingEach { top = 16, right = 0, bottom = 0, left = 0 }
        , Border.widthEach { top = 2, right = 0, bottom = 0, left = 0 }
        , Border.color theme.line
        ]
        [ prose [ Font.center, Font.semiBold, Region.announce ] (Calendar.dayLabel day ++ ", " ++ result)
        , prose [ Font.center, Font.size 15, Font.color theme.muted ]
            (if History.isCounted day model.history then
                "Se ricominci, i tentativi si cancellano, ma nelle statistiche resta la prima partita."

             else
                "Se ricominci, i tentativi si cancellano. Non conta per le statistiche."
            )
        , row [ centerX, spacing 10 ]
            [ Ui.primaryButtonWith [ htmlAttribute (Html.Attributes.id openGameId) ]
                theme
                { onPress = Just (Play (Daily day)), label = open }
            , Ui.secondaryButton theme { onPress = Just (Replay day), label = again }
            ]
        ]


legend : Theme -> MatchedChar -> String -> Element Msg
legend theme matched name =
    row [ spacing 6 ]
        [ el ([ width (px 16), height (px 16) ] ++ Ui.block theme (square 16) (Ui.Solved matched)) none
        , text name
        ]


viewDay : Theme -> Model -> Int -> Calendar.Month -> Maybe Int -> Maybe Int -> Element Msg
viewDay theme model today month chosen cell =
    let
        side =
            40

        frame content =
            el [ width fill ] (el [ centerX, width (px side), height (px side) ] content)

        number day =
            text (String.fromInt (Calendar.dayNumber day))
    in
    case cell of
        Nothing ->
            frame none

        Just day ->
            if day < 0 || day > today then
                frame (el [ centerX, centerY, Font.size 16, Font.color theme.muted, alpha 0.5 ] (number day))

            else
                let
                    ( kind, result ) =
                        case History.outcomeOfDay day model.history of
                            Just (Won _) ->
                                ( Ui.Solved (Exact ' '), "vinta" )

                            Just Lost ->
                                ( Ui.Solved (Missing ' '), "persa" )

                            Just Playing ->
                                ( Ui.Solved (Present ' '), "in corso" )

                            Nothing ->
                                ( Ui.Empty, "da giocare" )
                in
                frame <|
                    Ui.button
                        ([ width (px side)
                         , height (px side)
                         , Font.size 16
                         , htmlAttribute
                            (Html.Attributes.classList [ ( "to-play", kind == Ui.Empty ), ( "chosen", chosen == Just day ) ])
                         , if Daily day == model.mode then
                            Font.extraBold

                           else
                            Font.medium
                         , Ui.label (Calendar.dayLabel day ++ ", " ++ result)
                         ]
                            ++ Ui.block { theme | background = theme.surface } (square side) kind
                        )
                        { onPress =
                            Just
                                (if History.canReplay { today = today } day model.history then
                                    Open (Archive month (Just day))

                                 else
                                    Play (Daily day)
                                )
                        , label = Ui.glyph theme (square side) kind (number day)
                        }



-- STATISTICS


viewStatistics : Theme -> Model -> Element Msg
viewStatistics theme model =
    let
        stats =
            History.stats { today = Calendar.today model.now } model.history

        percentage =
            if stats.played == 0 then
                0

            else
                round (100 * toFloat stats.won / toFloat stats.played)

        figure value name =
            column [ width fill, spacing 6 ]
                [ el [ centerX, Font.size 30, Font.bold ] (text value)
                , el [ centerX, Font.size 14, Font.color theme.muted ] (text name)
                ]

        longest =
            List.map Tuple.second stats.distribution
                |> List.maximum
                |> Maybe.withDefault 0
                |> max 1
    in
    column [ spacing 22, width fill ]
        [ row [ width fill ]
            [ figure (String.fromInt stats.played) "giocate"
            , figure (String.fromInt percentage ++ "%") "vinte"
            , figure (String.fromInt stats.streak) "di fila"
            , figure (String.fromInt stats.bestStreak) "record"
            ]
        , column [ spacing 10, width fill ]
            [ el [ Region.heading 3, Font.semiBold ] (text "Tentativi per vincere")
            , column [ spacing 4, width fill ] (List.map (viewBar theme longest) stats.distribution)
            ]
        , prose [ Font.size 15, Font.color theme.muted ]
            ("Contano le parole giocate nel loro giorno, non quelle recuperate dopo."
                ++ (if model.history.imported == Nothing then
                        ""

                    else
                        " Ci sono anche le partite portate da Parle."
                   )
            )
        , el [ centerX ] <|
            Ui.secondaryButton theme
                { onPress = Just (Open (ImportStatistics ""))
                , label =
                    if model.history.imported == Nothing then
                        "Porta le statistiche da Parle"

                    else
                        "Porta di nuovo da Parle"
                }
        ]


{-| Parle is on another site, whose storage cannot be read from here: the statistics
have to be copied from there and pasted here.
-}
viewImport : Theme -> Model -> String -> Element Msg
viewImport theme model pasted =
    let
        found =
            History.importedFrom { today = Calendar.today model.now } pasted

        isAgain =
            model.history.imported /= Nothing
    in
    column [ spacing 18, width fill ]
        [ prose [] "Giocavi a Parle, la versione precedente? Puoi portare qui le partite, la serie e il record."
        , column [ spacing 10, width fill ]
            [ paragraph [ spacing 6 ]
                [ text "1. Apri le "
                , newTabLink
                    [ Font.semiBold
                    , Font.underline
                    , htmlAttribute (Html.Attributes.id importLinkId)
                    ]
                    { url = "https://pietroppeter.github.io/wordle-it/stats/"
                    , label = text "statistiche di Parle"
                    }
                , text " nel browser in cui giocavi."
                ]
            , prose [] "2. Premi “Copy stats”."
            , prose [] "3. Torna qui e incolla."
            ]
        , Input.text
            [ attribute "autocomplete" "off"
            , attribute "autocapitalize" "none"
            , attribute "spellcheck" "false"
            , Background.color theme.background
            , Border.color theme.typedLine
            , Border.width 2
            , Border.rounded (theme.look.round * 7 // 12)
            , Font.size 16
            ]
            { onChange = StatisticsPasted
            , text = pasted
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.size 16, Font.semiBold ] (text "Incolla qui")
            }
        , prose [ Font.size 16, Font.color theme.muted, Region.announce ]
            (case found of
                Just imported ->
                    let
                        won =
                            List.sum imported.distribution
                    in
                    String.join ", "
                        [ "Partite giocate: " ++ String.fromInt (won + imported.lost)
                        , "vinte: " ++ String.fromInt won
                        , "di fila: " ++ String.fromInt imported.streak
                        , "record: " ++ String.fromInt imported.bestStreak
                        ]
                        ++ "."

                Nothing ->
                    if String.trim pasted == "" then
                        if isAgain then
                            "Prenderanno il posto di quelle che avevi già portato."

                        else
                            "Si sommano alle partite che hai giocato qui."

                    else
                        "Non riconosco queste statistiche: copiale di nuovo dalla pagina di Parle."
            )
        , el [ centerX ] <|
            Ui.primaryButton theme
                { onPress = Maybe.map Import found
                , label = "Porta qui"
                }
        ]


viewBar : Theme -> Int -> ( Int, Int ) -> Element Msg
viewBar theme longest ( guesses, count ) =
    row [ width fill, spacing 10, Font.size 16 ]
        [ el [ width (px 12) ] (text (String.fromInt guesses))
        , row [ width fill, spacing 8 ]
            [ if count == 0 then
                none

              else
                el
                    [ width (fillPortion (count * 100))
                    , height (px 20)
                    , Background.color theme.exact
                    , Border.roundEach { topLeft = 0, bottomLeft = 0, topRight = 4, bottomRight = 4 }
                    ]
                    none
            , el [ width (px 28), Font.color theme.muted ] (text (String.fromInt count))
            , if count == longest then
                none

              else
                el [ width (fillPortion ((longest - count) * 100)) ] none
            ]
        ]



-- CHALLENGE


viewChallenge : Theme -> String -> Element Msg
viewChallenge theme word =
    let
        isComplete =
            String.length word == Game.wordLength

        isValid =
            isComplete && isParola word
    in
    column [ spacing 18, width fill ]
        [ prose [] "Scegli tu la parola da indovinare e manda il link a chi vuoi."
        , Input.text
            [ htmlAttribute (Html.Attributes.id challengeInputId)
            , attribute "autocomplete" "off"
            , attribute "autocapitalize" "characters"
            , attribute "spellcheck" "false"
            , htmlAttribute (onEnter (ShareChallenge word))
            , Background.color theme.background
            , Border.color theme.typedLine
            , Border.width 2
            , Border.rounded (theme.look.round * 7 // 12)
            , Font.size 28
            , Font.bold
            , Font.center
            , Font.letterSpacing 6
            ]
            { onChange = ChallengeTyped
            , text = word
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.size 16, Font.semiBold ] (text "La tua parola")
            }
        , prose [ Font.size 16, Font.color theme.muted, Region.announce ]
            (if isValid then
                "Ottima scelta: nel link la parola non si legge."

             else if isComplete then
                word ++ " non è nel dizionario, provane un’altra."

             else
                "Cinque lettere, senza accenti."
            )
        , el [ centerX ] <|
            Ui.primaryButton theme
                { onPress =
                    if isValid then
                        Just (ShareChallenge word)

                    else
                        Nothing
                , label = "Condividi la sfida"
                }
        ]


onEnter : msg -> Html.Attribute msg
onEnter msg =
    Html.Events.on "keydown"
        (Decode.field "key" Decode.string
            |> Decode.andThen
                (\key ->
                    if key == "Enter" then
                        Decode.succeed msg

                    else
                        Decode.fail "Not Enter"
                )
        )
