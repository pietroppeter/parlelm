module History exposing
    ( History
    , Stats
    , addGuess
    , decoder
    , empty
    , encode
    , guesses
    , outcomeOfDay
    , stats
    )

{-| Every game played on this device. Only the guesses are stored: everything else
(colors, results, statistics) is computed from them.
-}

import Dict exposing (Dict)
import Game exposing (Mode(..), Outcome(..))
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type alias History =
    { daily : Dict Int DailyGame
    , custom : Dict String (List String)
    , helpSeen : Bool
    }



-- `live` is True as long as the game is played on its own day: games recovered
-- later from the archive do not count for the statistics.


type alias DailyGame =
    { guesses : List String
    , live : Bool
    }


empty : History
empty =
    { daily = Dict.empty, custom = Dict.empty, helpSeen = False }


guesses : Mode -> History -> List String
guesses mode history =
    case mode of
        Daily day ->
            Dict.get day history.daily
                |> Maybe.map .guesses
                |> Maybe.withDefault []

        Custom word ->
            Dict.get word history.custom
                |> Maybe.withDefault []


addGuess : { today : Int } -> Mode -> String -> History -> History
addGuess { today } mode guess history =
    let
        updated =
            guesses mode history ++ [ guess ]
    in
    case mode of
        Daily day ->
            let
                wasLive =
                    Dict.get day history.daily
                        |> Maybe.map .live
                        |> Maybe.withDefault True
            in
            { history
                | daily =
                    Dict.insert day
                        { guesses = updated, live = wasLive && day == today }
                        history.daily
            }

        Custom word ->
            { history | custom = Dict.insert word updated history.custom }


outcomeOfDay : Int -> History -> Maybe Outcome
outcomeOfDay day history =
    Dict.get day history.daily
        |> Maybe.map (\game -> Game.outcome (Game.solution (Daily day)) game.guesses)



-- STATISTICS


type alias Stats =
    { played : Int
    , won : Int
    , streak : Int
    , bestStreak : Int
    , distribution : List ( Int, Int )
    }


stats : { today : Int } -> History -> Stats
stats { today } history =
    let
        results =
            Dict.filter (\_ game -> game.live) history.daily
                |> Dict.map (\day game -> Game.outcome (Game.solution (Daily day)) game.guesses)
                |> Dict.filter (\_ result -> result /= Playing)

        wins =
            Dict.filter (\_ result -> result /= Lost) results

        -- Fold over the won days in order, counting the consecutive ones
        step day _ run =
            let
                length =
                    if run.last == day - 1 then
                        run.length + 1

                    else
                        1
            in
            { last = day, length = length, best = max run.best length }

        streaks =
            Dict.foldl step { last = -1, length = 0, best = 0 } wins

        -- Today's word can still be won, so it does not break the streak yet
        isAlive =
            streaks.last
                == today
                || (streaks.last == today - 1 && Dict.get today results /= Just Lost)
    in
    { played = Dict.size results
    , won = Dict.size wins
    , streak =
        if isAlive then
            streaks.length

        else
            0
    , bestStreak = streaks.best
    , distribution =
        List.range 1 Game.maxGuesses
            |> List.map
                (\n -> ( n, List.length (List.filter ((==) (Won n)) (Dict.values wins)) ))
    }



-- JSON


encode : History -> Encode.Value
encode history =
    let
        encodeGuesses =
            Encode.list Encode.string
    in
    Encode.object
        [ ( "daily"
          , Encode.dict String.fromInt
                (\game ->
                    Encode.object
                        [ ( "guesses", encodeGuesses game.guesses )
                        , ( "live", Encode.bool game.live )
                        ]
                )
                history.daily
          )
        , ( "custom", Encode.dict identity encodeGuesses history.custom )
        , ( "helpSeen", Encode.bool history.helpSeen )
        ]


decoder : Decoder History
decoder =
    let
        guessesDecoder =
            Decode.list Decode.string
                |> Decode.map (List.filter isGuess >> List.take Game.maxGuesses)

        isGuess word =
            String.length word == Game.wordLength && String.all Char.isUpper word

        toDays =
            Dict.toList
                >> List.filterMap
                    (\( day, game ) -> Maybe.map (\d -> ( d, game )) (String.toInt day))
                >> Dict.fromList
    in
    Decode.map3 History
        (Decode.field "daily"
            (Decode.dict
                (Decode.map2 DailyGame
                    (Decode.field "guesses" guessesDecoder)
                    (Decode.field "live" Decode.bool)
                )
                |> Decode.map toDays
            )
        )
        (Decode.field "custom" (Decode.dict guessesDecoder))
        (Decode.field "helpSeen" Decode.bool)
