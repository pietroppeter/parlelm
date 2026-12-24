module View.Icon exposing
    ( backspace
    , calendar
    , chart
    , check
    , close
    , help
    , left
    , moon
    , palette
    , right
    , send
    , sun
    )

import Element exposing (Element)
import Svg exposing (circle, path, svg)
import Svg.Attributes as A


icon : List (Svg.Svg msg) -> Element msg
icon shapes =
    Element.html <|
        svg
            [ A.width "24"
            , A.height "24"
            , A.viewBox "0 0 24 24"
            , A.fill "none"
            , A.stroke "currentColor"
            , A.strokeWidth "2"
            , A.strokeLinecap "round"
            , A.strokeLinejoin "round"
            , A.style "display:block"
            ]
            shapes


line : String -> Svg.Svg msg
line d =
    path [ A.d d ] []


calendar : Element msg
calendar =
    icon [ line "M5 6h14v14H5zM5 10.5h14M9 3.5V7M15 3.5V7" ]


chart : Element msg
chart =
    icon [ line "M6 20v-7M12 20V5M18 20v-10" ]


help : Element msg
help =
    icon [ line "M8.5 8.8a3.6 3.6 0 1 1 5.4 3.1c-1.3.8-1.9 1.5-1.9 2.9M12 19v.01" ]


send : Element msg
send =
    icon [ line "M20.5 3.5L10 14M20.5 3.5L14 20.5L10 14L3.5 10z" ]


sun : Element msg
sun =
    icon
        [ circle [ A.cx "12", A.cy "12", A.r "4" ] []
        , line "M12 3v1.5M12 19.5V21M3 12h1.5M19.5 12H21M5.6 5.6l1.1 1.1M17.3 17.3l1.1 1.1M18.4 5.6l-1.1 1.1M6.7 17.3l-1.1 1.1"
        ]


moon : Element msg
moon =
    icon [ line "M20 14.2A8.2 8.2 0 0 1 9.8 4a8.2 8.2 0 1 0 10.2 10.2z" ]


palette : Element msg
palette =
    icon
        [ line "M12 3.5a8.5 8.5 0 1 0 0 17c1.6 0 2.2-1.1 1.8-2.3c-.5-1.5.4-2.7 2-2.7h2c1.6 0 2.7-1.3 2.7-3c0-5-3.8-9-8.5-9z"
        , line "M7.6 12.5v.01M9.6 8.2v.01M14.4 8.2v.01"
        ]


check : Element msg
check =
    icon [ line "M5 12.5l4.5 4.5L19 7.5" ]


close : Element msg
close =
    icon [ line "M6 6l12 12M18 6L6 18" ]


left : Element msg
left =
    icon [ line "M14.5 6l-6 6l6 6" ]


right : Element msg
right =
    icon [ line "M9.5 6l6 6l-6 6" ]


backspace : Element msg
backspace =
    icon [ line "M9 6h11v12H9L3.5 12zM12.5 9.8l4 4.4M16.5 9.8l-4 4.4" ]
