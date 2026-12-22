module Calendar exposing
    ( Month
    , countdown
    , dayLabel
    , dayNumber
    , monthLabel
    , monthOfDay
    , monthWeeks
    , nextMonth
    , previousMonth
    , today
    )

{-| Days are plain integers, counted from `Parole.inizio`.

The day changes at midnight UTC+1 (Italian standard time) for everyone, all year
round and wherever they are, so that friends abroad play the same word at the
same time.

-}

import Parole exposing (inizio)
import Time


msPerDay : Float
msPerDay =
    86400000


msSinceStart : Time.Posix -> Float
msSinceStart now =
    toFloat (Time.posixToMillis now - Time.posixToMillis inizio) + 3600000


today : Time.Posix -> Int
today now =
    floor (msSinceStart now / msPerDay)



-- Time left before the next word, as hh:mm:ss


countdown : Time.Posix -> String
countdown now =
    let
        left =
            ceiling ((toFloat (today now + 1) * msPerDay - msSinceStart now) / 1000)

        pad n =
            String.padLeft 2 '0' (String.fromInt n)
    in
    String.join ":"
        [ pad (left // 3600)
        , pad (modBy 60 (left // 60))
        , pad (modBy 60 left)
        ]



-- Midnight UTC of the given day: only to be read with Time.utc


toPosix : Int -> Time.Posix
toPosix day =
    Time.millisToPosix (Time.posixToMillis inizio + day * 86400000)


dayNumber : Int -> Int
dayNumber day =
    Time.toDay Time.utc (toPosix day)


dayLabel : Int -> String
dayLabel day =
    let
        date =
            toPosix day
    in
    String.join " "
        [ weekdayName (Time.toWeekday Time.utc date)
        , String.fromInt (Time.toDay Time.utc date)
        , monthName (Time.toMonth Time.utc date)
        , String.fromInt (Time.toYear Time.utc date)
        ]



-- MONTHS


{-| A month is identified by the day number of its first day.
-}
type Month
    = Month Int


monthOfDay : Int -> Month
monthOfDay day =
    Month (day - dayNumber day + 1)


nextMonth : Month -> Month
nextMonth (Month first) =
    -- No month is longer than 31 days, and none is shorter than 28
    monthOfDay (first + 31)


previousMonth : Month -> Month
previousMonth (Month first) =
    monthOfDay (first - 1)


monthLabel : Month -> String
monthLabel (Month first) =
    let
        date =
            toPosix first
    in
    monthName (Time.toMonth Time.utc date)
        ++ " "
        ++ String.fromInt (Time.toYear Time.utc date)



-- The weeks of a month, from Monday to Sunday. Cells outside the month are Nothing.


monthWeeks : Month -> List (List (Maybe Int))
monthWeeks ((Month first) as month) =
    let
        (Month next) =
            nextMonth month

        offset =
            weekdayIndex (Time.toWeekday Time.utc (toPosix first))

        cells =
            List.repeat offset Nothing
                ++ List.map Just (List.range first (next - 1))
    in
    splitWeeks cells


splitWeeks : List (Maybe Int) -> List (List (Maybe Int))
splitWeeks cells =
    if List.isEmpty cells then
        []

    else
        List.take 7 (cells ++ List.repeat 7 Nothing) :: splitWeeks (List.drop 7 cells)


weekdayIndex : Time.Weekday -> Int
weekdayIndex weekday =
    case weekday of
        Time.Mon ->
            0

        Time.Tue ->
            1

        Time.Wed ->
            2

        Time.Thu ->
            3

        Time.Fri ->
            4

        Time.Sat ->
            5

        Time.Sun ->
            6


weekdayName : Time.Weekday -> String
weekdayName weekday =
    case weekday of
        Time.Mon ->
            "lunedì"

        Time.Tue ->
            "martedì"

        Time.Wed ->
            "mercoledì"

        Time.Thu ->
            "giovedì"

        Time.Fri ->
            "venerdì"

        Time.Sat ->
            "sabato"

        Time.Sun ->
            "domenica"


monthName : Time.Month -> String
monthName month =
    case month of
        Time.Jan ->
            "gennaio"

        Time.Feb ->
            "febbraio"

        Time.Mar ->
            "marzo"

        Time.Apr ->
            "aprile"

        Time.May ->
            "maggio"

        Time.Jun ->
            "giugno"

        Time.Jul ->
            "luglio"

        Time.Aug ->
            "agosto"

        Time.Sep ->
            "settembre"

        Time.Oct ->
            "ottobre"

        Time.Nov ->
            "novembre"

        Time.Dec ->
            "dicembre"
