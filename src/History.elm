module History exposing
    ( History
    , Imported
    , Stats
    , addGuess
    , canReplay
    , decoder
    , empty
    , encode
    , guesses
    , import_
    , importedFrom
    , isCounted
    , outcomeOfDay
    , reset
    , stats
    )

{-| Every game played on this device. Only the guesses are stored: everything else
(colors, results, statistics) is computed from them. The only exception are the
statistics brought from Parle (wordle-it), which does not keep its past games.
-}

import Dict exposing (Dict)
import Game exposing (Mode(..), Outcome(..))
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type alias History =
    { daily : Dict Int DailyGame

    -- The first game of the days that are being played again, or have been: it is the
    -- one that counts for the statistics
    , counted : Dict Int (List String)
    , custom : Dict String (List String)
    , imported : Maybe Imported
    , helpSeen : Bool
    }



-- `live` is True when the game was started on its own day, and went on until the day
-- after at most, as it happens around midnight. Games recovered later from the
-- archive do not count for the statistics.


type alias DailyGame =
    { guesses : List String
    , live : Bool
    }


{-| The statistics of Parle, and the day they were brought here.
-}
type alias Imported =
    { day : Int
    , lost : Int
    , streak : Int
    , bestStreak : Int
    , distribution : List Int
    }


empty : History
empty =
    { daily = Dict.empty, counted = Dict.empty, custom = Dict.empty, imported = Nothing, helpSeen = False }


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
                live =
                    case Dict.get day history.daily of
                        Just game ->
                            game.live && today <= day + 1

                        Nothing ->
                            day == today && not (Dict.member day history.counted)
            in
            { history
                | daily =
                    Dict.insert day
                        { guesses = updated, live = live }
                        history.daily
            }

        Custom word ->
            { history | custom = Dict.insert word updated history.custom }


outcomeOfDay : Int -> History -> Maybe Outcome
outcomeOfDay day history =
    Dict.get day history.daily
        |> Maybe.map (\game -> Game.outcome (Game.solution (Daily day)) game.guesses)



-- PLAYING AGAIN


{-| Every game can be played again, except the one still going on that can count for the
statistics: starting it over would be a way to have more guesses.
-}
canReplay : { today : Int } -> Int -> History -> Bool
canReplay { today } day history =
    case Dict.get day history.daily of
        Just game ->
            isOver day game || not game.live || today > day + 1

        Nothing ->
            False


{-| Clears the game of a day. If it counted for the statistics, it still does.
-}
reset : Int -> History -> History
reset day history =
    { history
        | daily = Dict.remove day history.daily
        , counted =
            case Dict.get day history.daily of
                Just game ->
                    if game.live && isOver day game then
                        Dict.insert day game.guesses history.counted

                    else
                        history.counted

                Nothing ->
                    history.counted
    }


{-| Whether the statistics have a game of this day.
-}
isCounted : Int -> History -> Bool
isCounted day history =
    Dict.member day (countedGames history)


countedGames : History -> Dict Int (List String)
countedGames history =
    Dict.filter (\day game -> game.live && isOver day game) history.daily
        |> Dict.map (\_ game -> game.guesses)
        |> Dict.union history.counted


isOver : Int -> DailyGame -> Bool
isOver day game =
    Game.outcome (Game.solution (Daily day)) game.guesses /= Playing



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
            countedGames history
                |> Dict.map (\day -> Game.outcome (Game.solution (Daily day)))

        wins =
            Dict.filter (\_ result -> result /= Lost) results

        old =
            history.imported
                |> Maybe.withDefault (Imported 0 0 0 0 [])

        -- We do not know the day of the last game on Parle. The old streak is taken
        -- to go on in the first game played here, if it is not later than the day
        -- after the import.
        oldRun =
            { last =
                Dict.keys results
                    |> List.head
                    |> Maybe.map (\first -> min old.day (first - 1))
                    |> Maybe.withDefault old.day
            , length = old.streak
            , best = old.bestStreak
            }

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
            Dict.foldl step oldRun wins

        -- Today's word can still be won, so it does not break the streak yet
        isAlive =
            streaks.last
                == today
                || (streaks.last == today - 1 && Dict.get today results /= Just Lost)
    in
    { played = Dict.size results + old.lost + List.sum old.distribution
    , won = Dict.size wins + List.sum old.distribution
    , streak =
        if isAlive then
            streaks.length

        else
            0
    , bestStreak = streaks.best
    , distribution =
        List.map2
            (\n before ->
                ( n, before + List.length (List.filter ((==) (Won n)) (Dict.values wins)) )
            )
            (List.range 1 Game.maxGuesses)
            (old.distribution ++ List.repeat Game.maxGuesses 0)
    }



-- STATISTICS OF PARLE


{-| Reads what is copied by <https://pietroppeter.github.io/wordle-it/stats/>, such as
`{"currentStreak":2,"maxStreak":5,"guesses":{"1":0,"2":3,...,"fail":1},...}`,
also when there is other text around it.
-}
importedFrom : { today : Int } -> String -> Maybe Imported
importedFrom { today } pasted =
    let
        json =
            case ( String.indexes "{" pasted, List.reverse (String.indexes "}" pasted) ) of
                ( start :: _, end :: _ ) ->
                    String.slice start (end + 1) pasted

                _ ->
                    ""

        count name =
            Decode.oneOf
                [ Decode.field name natural
                , Decode.map (\_ -> 0) (missing name)
                ]

        parleDecoder =
            Decode.map4 (Imported today)
                (Decode.field "guesses" (count "fail"))
                (Decode.field "currentStreak" natural)
                (Decode.field "maxStreak" natural)
                (Decode.field "guesses"
                    (List.range 1 Game.maxGuesses
                        |> List.map (String.fromInt >> count)
                        |> List.foldr (Decode.map2 (::)) (Decode.succeed [])
                    )
                )

        isPossible imported =
            let
                won =
                    List.sum imported.distribution
            in
            (won + imported.lost > 0)
                && (imported.streak <= imported.bestStreak)
                && (imported.bestStreak <= won)
    in
    case Decode.decodeString parleDecoder json of
        Ok imported ->
            if isPossible imported then
                Just imported

            else
                Nothing

        Err _ ->
            Nothing


{-| Bringing the statistics again replaces the ones brought before.
-}
import_ : Imported -> History -> History
import_ imported history =
    { history | imported = Just imported }


natural : Decoder Int
natural =
    Decode.int
        |> Decode.andThen
            (\n ->
                if n >= 0 then
                    Decode.succeed n

                else
                    Decode.fail "A negative number"
            )


missing : String -> Decoder ()
missing name =
    Decode.maybe (Decode.field name Decode.value)
        |> Decode.andThen
            (\found ->
                if found == Nothing then
                    Decode.succeed ()

                else
                    Decode.fail "Not a number"
            )



-- JSON


encode : History -> Encode.Value
encode history =
    let
        encodeGuesses =
            Encode.list Encode.string
    in
    Encode.object
        ([ ( "daily"
           , Encode.dict String.fromInt
                (\game ->
                    Encode.object
                        [ ( "guesses", encodeGuesses game.guesses )
                        , ( "live", Encode.bool game.live )
                        ]
                )
                history.daily
           )
         , ( "counted", Encode.dict String.fromInt encodeGuesses history.counted )
         , ( "custom", Encode.dict identity encodeGuesses history.custom )
         , ( "helpSeen", Encode.bool history.helpSeen )
         ]
            ++ (case history.imported of
                    Just imported ->
                        [ ( "imported", encodeImported imported ) ]

                    Nothing ->
                        []
               )
        )


encodeImported : Imported -> Encode.Value
encodeImported imported =
    Encode.object
        [ ( "day", Encode.int imported.day )
        , ( "lost", Encode.int imported.lost )
        , ( "streak", Encode.int imported.streak )
        , ( "bestStreak", Encode.int imported.bestStreak )
        , ( "distribution", Encode.list Encode.int imported.distribution )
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
    Decode.map5 History
        (Decode.field "daily"
            (Decode.dict
                (Decode.map2 DailyGame
                    (Decode.field "guesses" guessesDecoder)
                    (Decode.field "live" Decode.bool)
                )
                |> Decode.map toDays
            )
        )
        (Decode.maybe (Decode.field "counted" (Decode.dict guessesDecoder |> Decode.map toDays))
            |> Decode.map (Maybe.withDefault Dict.empty)
        )
        (Decode.field "custom" (Decode.dict guessesDecoder))
        (Decode.maybe (Decode.field "imported" importedDecoder))
        (Decode.field "helpSeen" Decode.bool)


importedDecoder : Decoder Imported
importedDecoder =
    Decode.map5 Imported
        (Decode.field "day" Decode.int)
        (Decode.field "lost" Decode.int)
        (Decode.field "streak" Decode.int)
        (Decode.field "bestStreak" Decode.int)
        (Decode.field "distribution" (Decode.list Decode.int))
