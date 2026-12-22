module Theme exposing (Theme, dark, light)

import Element exposing (Color, rgb255, rgba255)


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
    , backdrop : Color
    }



-- `typed`, `typedLine` and `ink` are also in static/style.css, where they are the
-- starting colors of the tile flip.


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
    , backdrop = rgba255 43 24 41 0.45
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
    , backdrop = rgba255 10 4 10 0.65
    }
