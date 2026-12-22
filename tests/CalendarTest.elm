module CalendarTest exposing (suite)

import Calendar
import Expect
import Test exposing (Test, describe, test)
import Time


suite : Test
suite =
    describe "Calendar"
        [ describe "the day changes at midnight UTC+1"
            [ test "one second before" <|
                \_ -> Expect.equal 0 (Calendar.today (utc 1641250799000))
            , test "at midnight" <|
                \_ -> Expect.equal 1 (Calendar.today (utc 1641250800000))
            ]
        , test "countdown" <|
            \_ -> Expect.equal "01:00:01" (Calendar.countdown (utc 1641247199000))
        , test "label of the first day" <|
            \_ -> Expect.equal "lunedì 3 gennaio 2022" (Calendar.dayLabel 0)
        , test "label of a leap day" <|
            \_ -> Expect.equal "giovedì 29 febbraio 2024" (Calendar.dayLabel 787)
        , test "a month goes from Monday to Sunday" <|
            \_ ->
                -- February 2022 starts on a Tuesday
                Calendar.monthWeeks (Calendar.monthOfDay 40)
                    |> List.map (List.map (Maybe.map Calendar.dayNumber >> Maybe.withDefault 0))
                    |> Expect.equal
                        [ [ 0, 1, 2, 3, 4, 5, 6 ]
                        , [ 7, 8, 9, 10, 11, 12, 13 ]
                        , [ 14, 15, 16, 17, 18, 19, 20 ]
                        , [ 21, 22, 23, 24, 25, 26, 27 ]
                        , [ 28, 0, 0, 0, 0, 0, 0 ]
                        ]
        , test "months follow each other" <|
            \_ ->
                List.range 0 1500
                    |> List.map Calendar.monthOfDay
                    |> List.filter (\m -> Calendar.previousMonth (Calendar.nextMonth m) /= m)
                    |> Expect.equal []
        ]


utc : Int -> Time.Posix
utc =
    Time.millisToPosix
