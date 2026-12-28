module View.Ui exposing
    ( Block(..)
    , block
    , button
    , glyph
    , iconButton
    , keyWeight
    , label
    , letterCase
    , letterWeight
    , pageTexture
    , primaryButton
    , primaryButtonWith
    , secondaryButton
    , status
    , texture
    , titleWeight
    )

{-| The building blocks shared by the board, the keyboard and the dialogs.

Every match has its own shape as well as its own color, so that the game can also be
played without telling the colors apart. In the default style a disc is exact, a leaf is
present, a square is missing.

-}

import Element exposing (..)
import Element.Background as Background
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html
import Html.Attributes
import Html.Events
import Json.Decode as Decode
import Theme exposing (Look, Shape, Theme)
import Types exposing (Msg(..))
import Word exposing (MatchedChar(..))


type Block
    = Solved MatchedChar
    | Typed
    | Empty
    | Action


{-| The shape and the colors of a block: a tile, a key or a sample of them.
The size is needed because the corners depend on the shorter side.
-}
block : Theme -> { width : Int, height : Int } -> Block -> List (Attribute msg)
block theme size kind =
    let
        look =
            theme.look

        shape =
            shapeOf look kind

        paint =
            paintOf theme kind

        side =
            toFloat (min size.width size.height)

        -- On small blocks the borders and the texture are smaller too
        ratio =
            side / 66

        isKey =
            case kind of
                Solved _ ->
                    size.width /= size.height

                Action ->
                    True

                _ ->
                    False

        borderWidth =
            if paint.border == 0 then
                0

            else if isKey then
                max 1 (toFloat paint.border * 0.6)

            else
                max 1 (toFloat paint.border * min 1 (ratio + 0.15))

        textureRatio =
            clamp 0.45 1 (ratio * 1.2)

        outer =
            outline shape side
                ++ (if borderWidth > 0 then
                        [ Html.Attributes.style "background-color" (css paint.line) ]

                    else
                        []
                   )

        inner =
            outline shape (side - 2 * borderWidth)
                ++ [ Html.Attributes.style "inset" (pixels borderWidth)
                   , Html.Attributes.style "background-color" (css paint.fill)
                   ]
                ++ texture paint.image
                    (Tuple.mapBoth ((*) textureRatio) ((*) textureRatio) look.tileImageSize)
    in
    [ Font.color paint.ink
    , behindContent
        (html
            (Html.div (Html.Attributes.class "shape" :: outer)
                [ Html.div (Html.Attributes.class "shape fill" :: inner) [] ]
            )
        )
    ]


type alias Paint =
    { fill : Color
    , ink : Color
    , line : Color
    , border : Int
    , image : String
    }


paintOf : Theme -> Block -> Paint
paintOf theme kind =
    let
        solved fill ink image =
            Paint fill ink theme.edge theme.look.outline image
    in
    case kind of
        Solved (Exact _) ->
            solved theme.exact theme.exactInk theme.exactImage

        Solved (Present _) ->
            solved theme.present theme.presentInk theme.presentImage

        Solved (Missing _) ->
            solved theme.missing theme.missingInk theme.missingImage

        Solved (Unknown _) ->
            solved theme.key theme.ink ""

        Action ->
            solved theme.accent theme.accentInk ""

        Typed ->
            Paint theme.typed theme.ink theme.typedLine theme.look.border ""

        Empty ->
            Paint theme.background theme.ink theme.line theme.look.border ""


shapeOf : Look -> Block -> Shape
shapeOf look kind =
    case kind of
        Solved (Exact _) ->
            look.exact

        Solved (Present _) ->
            look.present

        Solved (Missing _) ->
            look.missing

        Solved (Unknown _) ->
            look.key

        Action ->
            look.key

        Typed ->
            look.typed

        Empty ->
            look.typed


outline : Shape -> Float -> List (Html.Attribute msg)
outline shape side =
    if shape.polygon /= "" then
        [ Html.Attributes.style "clip-path" shape.polygon ]

    else
        [ Html.Attributes.style "border-radius"
            (String.join " " (List.map (\corner -> pixels (corner * side)) shape.corners))
        ]


texture : String -> ( Float, Float ) -> List (Html.Attribute msg)
texture image ( w, h ) =
    if image == "" then
        []

    else
        [ Html.Attributes.style "background-image" image
        , Html.Attributes.style "background-size" (pixels w ++ " " ++ pixels h)
        ]


{-| The background of the page. When it moves, it is on layers of its own, so that the
browser does not have to draw the page again at every step.
-}
pageTexture : Theme -> List (Attribute msg)
pageTexture theme =
    let
        ( w, h ) =
            theme.look.pageImageSize

        -- Html.Attributes.style cannot set custom properties
        variables =
            Html.Attributes.attribute "style"
                ("--image:" ++ theme.pageImage ++ ";--w:" ++ String.fromFloat w ++ ";--h:" ++ String.fromFloat h)
    in
    if theme.pageImage == "" || theme.look.pageMotion == "" then
        List.map htmlAttribute (texture theme.pageImage theme.look.pageImageSize)

    else
        [ behindContent
            (html
                (Html.div [ Html.Attributes.class ("moving moto-" ++ theme.look.pageMotion), variables ]
                    [ Html.div [] [ Html.div [] [] ]
                    , Html.div [] [ Html.div [] [] ]
                    ]
                )
            )
        ]


pixels : Float -> String
pixels n =
    String.fromFloat n ++ "px"


css : Color -> String
css color =
    let
        { red, green, blue, alpha } =
            toRgb color

        channel n =
            String.fromInt (round (n * 255))
    in
    "rgba(" ++ String.join "," [ channel red, channel green, channel blue, String.fromFloat alpha ] ++ ")"


{-| A letter, or a number, moved to where its block has room for it.
-}
glyph : Theme -> { width : Int, height : Int } -> Block -> Element msg -> Element msg
glyph theme size kind content =
    let
        shape =
            shapeOf theme.look kind
    in
    el
        [ centerX
        , centerY
        , scale shape.scale
        , moveRight (shape.dx * toFloat size.width)
        , moveDown (shape.dy * toFloat size.height)
        ]
        content


{-| How a letter is written on tiles and keys.
-}
letterCase : Theme -> String -> String
letterCase theme =
    if theme.look.isLower then
        String.toLower

    else
        identity



-- FONT WEIGHTS: fonts with only one weight are never made bolder


letterWeight : Theme -> Attribute msg
letterWeight theme =
    fontWeight theme.look.weight


titleWeight : Theme -> Attribute msg
titleWeight theme =
    if theme.look.weight < 600 then
        fontWeight theme.look.weight

    else
        fontWeight (min 900 (theme.look.weight + 100))


keyWeight : Theme -> Attribute msg
keyWeight theme =
    fontWeight (max 400 (theme.look.weight - 100))


fontWeight : Int -> Attribute msg
fontWeight weight =
    htmlAttribute (Html.Attributes.style "font-weight" (String.fromInt weight))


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
primaryButton =
    primaryButtonWith []


primaryButtonWith : List (Attribute Msg) -> Theme -> { onPress : Maybe Msg, label : String } -> Element Msg
primaryButtonWith attrs theme config =
    button
        ([ height (px 48)
         , paddingXY 24 0
         , Border.rounded theme.look.round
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
            ++ attrs
        )
        { onPress = config.onPress, label = el [ centerX, centerY ] (text config.label) }


secondaryButton : Theme -> { onPress : Maybe Msg, label : String } -> Element Msg
secondaryButton theme config =
    button
        [ height (px 48)
        , paddingXY 22 0
        , Border.rounded theme.look.round
        , Border.width 2
        , Border.color theme.typedLine
        , Font.semiBold
        , mouseOver [ Background.color theme.typed ]
        ]
        { onPress = config.onPress, label = el [ centerX, centerY ] (text config.label) }
