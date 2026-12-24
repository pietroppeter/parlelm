module Theme exposing (Look, Shape, Style, Theme, corners, default, fromFlags)

{-| How the game looks. A style is a light and a dark theme that share the same look:
shapes, sizes, font and animations.

The default style is the one written here. The others are in static/styles.js, which
reads them from the address of the page and passes them to Elm as flags.

-}

import Element exposing (Color, rgb255, rgba255)
import Json.Decode as Decode exposing (Decoder)


type alias Style =
    { light : Theme
    , dark : Theme
    }


type alias Theme =
    { background : Color
    , surface : Color
    , ink : Color
    , muted : Color
    , line : Color
    , accent : Color
    , accentInk : Color
    , typed : Color
    , typedLine : Color
    , exact : Color
    , exactInk : Color
    , present : Color
    , presentInk : Color
    , missing : Color
    , missingInk : Color
    , key : Color
    , edge : Color
    , backdrop : Color

    -- CSS images, or empty strings
    , pageImage : String
    , exactImage : String
    , presentImage : String
    , missingImage : String
    , look : Look
    }


type alias Look =
    { font : String
    , isSerif : Bool

    -- A font so wide that whole words need a smaller size
    , isWide : Bool
    , weight : Int

    -- Size of the letters, in hundredths of the side of their tile
    , letter : Int
    , isLower : Bool
    , gap : Int

    -- Borders of the tiles to be filled and of all the others
    , border : Int
    , outline : Int

    -- Corners of the buttons
    , round : Int
    , pageImageSize : ( Float, Float )

    -- How the background moves, or an empty string: a name in static/animations.css
    , pageMotion : String
    , tileImageSize : ( Float, Float )
    , exact : Shape
    , present : Shape
    , missing : Shape
    , typed : Shape
    , key : Shape

    -- Names of the animations in static/animations.css
    , reveal : String
    , typing : String
    , refuse : String
    , win : String

    -- Percentage of the usual speed
    , speed : Int
    }


{-| The outline is either four rounded corners, clockwise from the top left and relative
to the side, or a CSS polygon. The letter is scaled and moved to be inside of it.
-}
type alias Shape =
    { corners : List Float
    , polygon : String
    , scale : Float
    , dx : Float
    , dy : Float
    }


corners : Float -> Float -> Float -> Float -> Shape
corners a b c d =
    { corners = [ a, b, c, d ], polygon = "", scale = 1, dx = 0, dy = 0 }



-- DEFAULT: the same values are in static/styles.js, as the style "oggi"


default : Style
default =
    { light = light, dark = dark }


defaultLook : Look
defaultLook =
    { font = "Bricolage Grotesque"
    , isSerif = False
    , isWide = False
    , weight = 700
    , letter = 54
    , isLower = False
    , gap = 6
    , border = 2
    , outline = 0
    , round = 24
    , pageImageSize = ( 28, 28 )
    , pageMotion = ""
    , tileImageSize = ( 14, 14 )
    , exact = corners 0.5 0.5 0.5 0.5
    , present = corners 0.5 0.1 0.5 0.1
    , missing = corners 0.1 0.1 0.1 0.1
    , typed = corners 0.2 0.2 0.2 0.2
    , key = corners 0.2 0.2 0.2 0.2
    , reveal = "gira"
    , typing = "pop"
    , refuse = "scuoti"
    , win = "nessuna"
    , speed = 100
    }


light : Theme
light =
    { background = rgb255 255 251 232
    , surface = rgb255 255 255 250
    , ink = rgb255 43 24 41
    , muted = rgb255 115 90 111
    , line = rgb255 240 200 232
    , accent = rgb255 128 0 128
    , accentInk = rgb255 255 251 232
    , typed = rgb255 255 214 249
    , typedLine = rgb255 255 142 236
    , exact = rgb255 128 0 128
    , exactInk = rgb255 255 251 232
    , present = rgb255 255 223 0
    , presentInk = rgb255 43 24 41
    , missing = rgb255 88 67 85
    , missingInk = rgb255 255 251 232
    , key = rgb255 255 205 247
    , edge = rgb255 43 24 41
    , backdrop = rgba255 43 24 41 0.45
    , pageImage = ""
    , exactImage = ""
    , presentImage = ""
    , missingImage = ""
    , look = defaultLook
    }


dark : Theme
dark =
    { background = rgb255 29 18 30
    , surface = rgb255 43 28 44
    , ink = rgb255 255 243 222
    , muted = rgb255 196 170 191
    , line = rgb255 86 60 84
    , accent = rgb255 255 175 243
    , accentInk = rgb255 43 24 41
    , typed = rgb255 74 45 73
    , typedLine = rgb255 255 175 243
    , exact = rgb255 168 44 190
    , exactInk = rgb255 255 251 232
    , present = rgb255 255 223 0
    , presentInk = rgb255 43 24 41
    , missing = rgb255 58 45 58
    , missingInk = rgb255 178 158 174
    , key = rgb255 112 72 109
    , edge = rgb255 255 243 222
    , backdrop = rgba255 10 4 10 0.65
    , pageImage = ""
    , exactImage = ""
    , presentImage = ""
    , missingImage = ""
    , look = defaultLook
    }



-- DECODING


{-| The style made by `forElm` in static/styles.js, or the default one.
-}
fromFlags : Decode.Value -> Style
fromFlags value =
    Decode.decodeValue decoder value
        |> Result.withDefault default


decoder : Decoder Style
decoder =
    Decode.field "look" lookDecoder
        |> Decode.andThen
            (\look ->
                Decode.map2 Style
                    (Decode.field "light" (themeDecoder look (\( r, g, b ) -> rgba255 r g b 0.45)))
                    (Decode.field "dark" (themeDecoder look (\_ -> rgba255 10 4 10 0.65)))
            )


{-| Applies one more argument to a decoder: Json.Decode stops at map8.
-}
with : Decoder a -> Decoder (a -> b) -> Decoder b
with =
    Decode.map2 (|>)


themeDecoder : Look -> (( Int, Int, Int ) -> Color) -> Decoder Theme
themeDecoder look backdropOf =
    let
        rgb =
            Decode.map3 (\r g b -> ( r, g, b ))
                (Decode.index 0 Decode.int)
                (Decode.index 1 Decode.int)
                (Decode.index 2 Decode.int)

        color name =
            Decode.at [ "colors", name ] rgb
                |> Decode.map (\( r, g, b ) -> rgb255 r g b)

        image name =
            Decode.field name Decode.string
    in
    Decode.succeed Theme
        |> with (color "background")
        |> with (color "surface")
        |> with (color "ink")
        |> with (color "muted")
        |> with (color "line")
        |> with (color "accent")
        |> with (color "accentInk")
        |> with (color "typed")
        |> with (color "typedLine")
        |> with (color "exact")
        |> with (color "exactInk")
        |> with (color "present")
        |> with (color "presentInk")
        |> with (color "missing")
        |> with (color "missingInk")
        |> with (color "key")
        |> with (color "edge")
        |> with (Decode.map backdropOf (Decode.at [ "colors", "ink" ] rgb))
        |> with (image "pageImage")
        |> with (image "exactImage")
        |> with (image "presentImage")
        |> with (image "missingImage")
        |> with (Decode.succeed look)


lookDecoder : Decoder Look
lookDecoder =
    let
        int name =
            Decode.field name Decode.int

        string name =
            Decode.field name Decode.string

        bool name =
            Decode.field name Decode.bool

        size name ratio =
            Decode.map2 (\side r -> ( side, side * r ))
                (Decode.field name Decode.float)
                (Decode.field ratio Decode.float)

        shape name =
            Decode.at [ "shapes", name ] shapeDecoder
    in
    Decode.succeed Look
        |> with (string "font")
        |> with (bool "isSerif")
        |> with (bool "isWide")
        |> with (int "weight")
        |> with (int "letter")
        |> with (bool "lower")
        |> with (int "gap")
        |> with (int "border")
        |> with (int "outline")
        |> with (int "round")
        |> with (size "pageSize" "pageRatio")
        |> with (string "pageMotion")
        |> with (size "tileSize" "tileRatio")
        |> with (shape "exact")
        |> with (shape "present")
        |> with (shape "missing")
        |> with (shape "typed")
        |> with (shape "key")
        |> with (string "reveal")
        |> with (string "typing")
        |> with (string "refuse")
        |> with (string "win")
        |> with (int "speed")


shapeDecoder : Decoder Shape
shapeDecoder =
    Decode.map5 Shape
        (Decode.field "corners" (Decode.list Decode.float))
        (Decode.field "polygon" Decode.string)
        (Decode.field "scale" Decode.float)
        (Decode.field "dx" Decode.float)
        (Decode.field "dy" Decode.float)
