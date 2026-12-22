module GameTest exposing (suite)

import Challenge
import Expect
import Game exposing (Mode(..), Outcome(..))
import History exposing (History)
import Json.Decode as Decode
import Parole
import Sharing
import Test exposing (Test, describe, test)
import Validate
import Word exposing (MatchedChar(..))


suite : Test
suite =
    describe "Game"
        [ describe "words"
            [ test "every secret word can be guessed" <|
                \_ ->
                    List.filter (not << Validate.isParola) Parole.segrete
                        |> Expect.equal []
            , test "the list of secret words starts again when it is over" <|
                \_ ->
                    Validate.secretWord (List.length Parole.segrete)
                        |> Expect.equal (Validate.secretWord 0)
            ]
        , describe "outcome"
            [ test "won" <|
                \_ -> Expect.equal (Won 2) (Game.outcome "FURBA" [ "BUFFA", "FURBA" ])
            , test "won with the last guess" <|
                \_ -> Expect.equal (Won 6) (Game.outcome "FURBA" (List.repeat 5 "BUFFA" ++ [ "FURBA" ]))
            , test "lost" <|
                \_ -> Expect.equal Lost (Game.outcome "FURBA" (List.repeat 6 "BUFFA"))
            , test "playing" <|
                \_ -> Expect.equal Playing (Game.outcome "FURBA" (List.repeat 5 "BUFFA"))
            ]
        , describe "keys show the best match so far"
            [ test "exact after present" <|
                \_ -> Expect.equal (Exact 'A') (Game.keyStatus [ [ Present 'A' ], [ Exact 'A' ] ] 'A')
            , test "exact before missing" <|
                \_ -> Expect.equal (Exact 'A') (Game.keyStatus [ [ Exact 'A', Missing 'A' ] ] 'A')
            , test "present after missing" <|
                \_ -> Expect.equal (Present 'A') (Game.keyStatus [ [ Missing 'A', Present 'A' ] ] 'A')
            , test "unknown" <|
                \_ -> Expect.equal (Unknown 'B') (Game.keyStatus [ [ Exact 'A' ] ] 'B')
            ]
        , describe "challenge links"
            [ test "every word survives the round trip" <|
                \_ ->
                    List.map String.toUpper Parole.parole
                        |> List.filter (\w -> Challenge.decode (Challenge.encode w) /= Just w)
                        |> Expect.equal []
            , test "broken codes are refused" <|
                \_ ->
                    List.map Challenge.decode [ "", "abc", "ab1de", "abcdef" ]
                        |> Expect.equal [ Nothing, Nothing, Nothing, Nothing ]
            ]
        , describe "shared text"
            [ test "today" <|
                \_ ->
                    Game.shareText { baseUrl = "https://parle.it/", today = 3, sharing = Sharing.default } (Daily 3) [ Validate.secretWord 3 ]
                        |> Expect.equal "Parlelm 3 1/6\n🟣🟣🟣🟣🟣\nhttps://parle.it/"
            , test "a past day has its own link" <|
                \_ ->
                    Game.shareText { baseUrl = "https://parle.it/", today = 4, sharing = Sharing.default } (Daily 3) [ Validate.secretWord 3 ]
                        |> String.endsWith "https://parle.it/#giorno=3"
                        |> Expect.equal True
            , test "with other emoji and no link" <|
                \_ ->
                    Game.shareText
                        { baseUrl = "https://parle.it/"
                        , today = 4
                        , sharing = { exact = "🌊", present = "🔴", missing = "⬛", hasLink = False }
                        }
                        (Custom "FURBA")
                        [ "BUFFA" ]
                        |> Expect.equal "Parlelm sfida X/6\n🔴🌊🔴⬛🌊"
            , test "never contains the word of a challenge" <|
                \_ ->
                    Game.shareText { baseUrl = "https://parle.it/", today = 4, sharing = Sharing.default } (Custom "FURBA") (List.repeat 6 "BUFFA")
                        |> Expect.equal
                            ("Parlelm sfida X/6\n"
                                ++ String.repeat 6 "🟡🟣🟡⚫🟣\n"
                                ++ Challenge.url "https://parle.it/" "FURBA"
                            )
            ]
        , describe "statistics"
            [ test "consecutive wins, today still to be played" <|
                \_ ->
                    playedOn [ 1, 3, 4 ]
                        |> History.stats { today = 5 }
                        |> (\s -> ( s.streak, s.bestStreak, s.won ))
                        |> Expect.equal ( 2, 2, 3 )
            , test "a skipped day breaks the streak" <|
                \_ ->
                    playedOn [ 1, 2, 3 ]
                        |> History.stats { today = 5 }
                        |> (\s -> ( s.streak, s.bestStreak ))
                        |> Expect.equal ( 0, 3 )
            , test "losing today breaks the streak" <|
                \_ ->
                    List.range 1 6
                        |> List.foldl (\_ -> History.addGuess { today = 3 } (Daily 3) "ZUPPA") (playedOn [ 1, 2 ])
                        |> History.stats { today = 3 }
                        |> (\s -> ( s.played, s.won, s.streak ))
                        |> Expect.equal ( 3, 2, 0 )
            , test "games from the archive do not count" <|
                \_ ->
                    History.addGuess { today = 9 } (Daily 2) (Validate.secretWord 2) History.empty
                        |> History.stats { today = 9 }
                        |> .played
                        |> Expect.equal 0
            , test "distribution" <|
                \_ ->
                    History.addGuess { today = 1 } (Daily 1) "ZUPPA" History.empty
                        |> winOn 1
                        |> winOn 2
                        |> History.stats { today = 2 }
                        |> .distribution
                        |> Expect.equal [ ( 1, 1 ), ( 2, 1 ), ( 3, 0 ), ( 4, 0 ), ( 5, 0 ), ( 6, 0 ) ]
            ]
        , test "the history survives being saved" <|
            \_ ->
                let
                    history =
                        playedOn [ 1, 2 ]
                            |> History.addGuess { today = 2 } (Custom "FURBA") "BUFFA"
                in
                History.encode history
                    |> Decode.decodeValue History.decoder
                    |> Expect.equal (Ok history)
        ]


playedOn : List Int -> History
playedOn =
    List.foldl winOn History.empty


winOn : Int -> History -> History
winOn day =
    History.addGuess { today = day } (Daily day) (Validate.secretWord day)
