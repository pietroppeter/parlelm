module View.Ui exposing
    ( Shape(..)
    , blockAttr
    , button
    , iconButton
    , label
    , primaryButton
    , secondaryButton
    , shapeOf
    , status
    )

{-| The building blocks shared by the board, the keyboard and the dialogs.

Every match has its own shape as well as its own color, so that the game can also be
played without telling the colors apart: a disc is exact, a leaf is present, a square
is missing.

-}

import Element exposing (..)
import Element.Background as Background
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html.Attributes
import Html.Events
import Json.Decode as Decode
import Theme exposing (Theme)
import Types exposing (Msg(..))
import Word exposing (MatchedChar(..))


type Shape
    = Disc
    | Leaf
    | Square
    | Soft


shapeOf : MatchedChar -> Shape
shapeOf matched =
    case matched of
        Exact _ ->
            Disc

        Present _ ->
            Leaf

        Missing _ ->
            Square

        Unknown _ ->
            Soft


{-| Colors and corners of a block with the given match and side length.
-}
blockAttr : Theme -> Int -> MatchedChar -> List (Attribute msg)
blockAttr theme side matched =
    let
        colors background ink =
            [ Background.color background
            , Border.color background
            , Font.color ink
            ]
    in
    corners side (shapeOf matched)
        :: (case matched of
                Exact _ ->
                    colors theme.exact theme.exactInk

                Present _ ->
                    colors theme.present theme.presentInk

                Missing _ ->
                    colors theme.missing theme.missingInk

                Unknown _ ->
                    colors theme.key theme.ink
           )


corners : Int -> Shape -> Attribute msg
corners side shape =
    case shape of
        Disc ->
            Border.rounded (side // 2)

        Leaf ->
            Border.roundEach
                { topLeft = side // 2
                , topRight = side // 10
                , bottomRight = side // 2
                , bottomLeft = side // 10
                }

        Square ->
            Border.rounded (side // 10)

        Soft ->
            Border.rounded (side // 5)


{-| The spoken description of a match.
-}
status : MatchedChar -> String
status matched =
    case matched of
        Exact _ ->
            "al posto giusto"

        Present _ ->
            "in un altro posto"

        Missing _ ->
            "assente"

        Unknown _ ->
            ""


label : String -> Attribute msg
label =
    Region.description



-- BUTTONS


{-| A button that does not take the focus when it is clicked, otherwise the next
Enter on the physical keyboard would press it again instead of confirming a word.
-}
button : List (Attribute Msg) -> { onPress : Maybe Msg, label : Element Msg } -> Element Msg
button attrs =
    Input.button
        (htmlAttribute
            (Html.Events.preventDefaultOn "mousedown" (Decode.succeed ( NoOp, True )))
            :: attrs
        )


iconButton : Theme -> String -> Msg -> Element Msg -> Element Msg
iconButton theme name msg icon =
    button
        [ width (px 40)
        , height (px 40)
        , Border.rounded 20
        , Font.color theme.ink
        , mouseOver [ Background.color theme.typed ]
        , label name
        , htmlAttribute (Html.Attributes.title name)
        ]
        { onPress = Just msg, label = el [ centerX, centerY ] icon }


primaryButton : Theme -> { onPress : Maybe Msg, label : String } -> Element Msg
primaryButton theme config =
    button
        [ height (px 48)
        , paddingXY 24 0
        , Border.rounded 24
        , Background.color theme.accent
        , Font.color theme.accentInk
        , Font.semiBold
        , alpha
            (if config.onPress == Nothing then
                0.45

             else
                1
            )
        ]
        { onPress = config.onPress, label = el [ centerX, centerY ] (text config.label) }


secondaryButton : Theme -> { onPress : Maybe Msg, label : String } -> Element Msg
secondaryButton theme config =
    button
        [ height (px 48)
        , paddingXY 22 0
        , Border.rounded 24
        , Border.width 2
        , Border.color theme.typedLine
        , Font.semiBold
        , mouseOver [ Background.color theme.typed ]
        ]
        { onPress = config.onPress, label = el [ centerX, centerY ] (text config.label) }
