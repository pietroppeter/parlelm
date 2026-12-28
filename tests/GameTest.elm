module GameTest exposing (suite)

import Challenge
import Expect
import Game exposing (Mode(..), Outcome(..))
import History exposing (History)
import Json.Decode as Decode
import Messages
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
        , describe "messages"
            [ test "there is one for every number of guesses" <|
                \_ ->
                    List.map (Messages.ofWin Messages.default) (List.range 1 Game.maxGuesses)
                        |> List.filter ((/=) "")
                        |> List.length
                        |> Expect.equal Game.maxGuesses
            , test "the word is always told after a loss" <|
                \_ ->
                    List.map (\lost -> Messages.ofLoss { won = [], lost = lost } "FURBA")
                        [ "Era PAROLA", "PAROLA, uffa", "Peccato!" ]
                        |> Expect.equal [ "Era FURBA", "FURBA, uffa", "Peccato! Era FURBA" ]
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
            , test "a game finished after midnight counts and keeps the streak" <|
                \_ ->
                    playedOn [ 1, 2 ]
                        |> History.addGuess { today = 3 } (Daily 3) "ZUPPA"
                        |> History.addGuess { today = 4 } (Daily 3) (Validate.secretWord 3)
                        |> winOn 4
                        |> History.stats { today = 4 }
                        |> (\s -> ( s.played, s.streak ))
                        |> Expect.equal ( 4, 4 )
            , test "a game finished two days later does not count" <|
                \_ ->
                    History.empty
                        |> History.addGuess { today = 3 } (Daily 3) "ZUPPA"
                        |> History.addGuess { today = 5 } (Daily 3) (Validate.secretWord 3)
                        |> History.stats { today = 5 }
                        |> .played
                        |> Expect.equal 0
            , test "yesterday's word started today does not count" <|
                \_ ->
                    History.addGuess { today = 4 } (Daily 3) (Validate.secretWord 3) History.empty
                        |> History.stats { today = 4 }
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
        , describe "statistics of Parle"
            [ test "are added to the ones of the games played here" <|
                \_ ->
                    playedOn [ 10 ]
                        |> import_ 10 parle
                        |> History.stats { today = 10 }
                        |> Expect.equal
                            { played = 317
                            , won = 307
                            , streak = 5
                            , bestStreak = 60
                            , distribution = [ ( 1, 2 ), ( 2, 16 ), ( 3, 92 ), ( 4, 86 ), ( 5, 74 ), ( 6, 37 ) ]
                            }
            , test "the streak is alive on the day after, and then it is over" <|
                \_ ->
                    List.map (\today -> (History.stats { today = today } (import_ 10 parle History.empty)).streak)
                        [ 10, 11, 12 ]
                        |> Expect.equal [ 4, 4, 0 ]
            , test "the streak goes on with the games of the next days" <|
                \_ ->
                    import_ 10 parle History.empty
                        |> winOn 11
                        |> winOn 12
                        |> History.stats { today = 12 }
                        |> .streak
                        |> Expect.equal 6
            , test "the streak does not go on after a skipped day" <|
                \_ ->
                    import_ 10 parle History.empty
                        |> winOn 12
                        |> History.stats { today = 12 }
                        |> .streak
                        |> Expect.equal 1
            , test "bringing them again replaces them" <|
                \_ ->
                    import_ 10 parle History.empty
                        |> import_ 11 parle
                        |> History.stats { today = 11 }
                        |> .played
                        |> Expect.equal 316
            , test "other text around them is ignored" <|
                \_ ->
                    History.importedFrom { today = 1 } ("Copied to clipboard: \"" ++ parle ++ "\"")
                        |> Expect.notEqual Nothing
            , test "what is not valid is refused" <|
                \_ ->
                    [ ""
                    , "ciao"
                    , "{}"
                    , String.replace "\"1\":1" "\"1\":-1" parle
                    , String.replace "\"maxStreak\":60" "\"maxStreak\":999" parle
                    , String.replace "\"2\":16" "\"2\":\"16\"" parle
                    ]
                        |> List.filterMap (History.importedFrom { today = 1 })
                        |> Expect.equal []
            , test "survive being saved" <|
                \_ ->
                    let
                        history =
                            import_ 10 parle (playedOn [ 10 ])
                    in
                    History.encode history
                        |> Decode.decodeValue History.decoder
                        |> Expect.equal (Ok history)
            , test "a history saved before they existed can still be read" <|
                \_ ->
                    Decode.decodeString History.decoder "{\"daily\":{},\"custom\":{},\"helpSeen\":true}"
                        |> Result.map .imported
                        |> Expect.equal (Ok Nothing)
            ]
        , describe "playing again"
            [ test "clears the game" <|
                \_ ->
                    playedOn [ 1, 2 ]
                        |> History.reset 1
                        |> (\h -> ( History.guesses (Daily 1) h, History.outcomeOfDay 1 h, History.outcomeOfDay 2 h ))
                        |> Expect.equal ( [], Nothing, Just (Won 1) )
            , test "the first game is the one that counts, as many times as it is played again" <|
                \_ ->
                    playedOn [ 1, 2, 3 ]
                        |> History.reset 2
                        |> lose 2
                        |> History.reset 2
                        |> lose 2
                        |> History.stats { today = 3 }
                        |> Expect.equal (History.stats { today = 3 } (playedOn [ 1, 2, 3 ]))
            , test "today's word lost and then won is still lost" <|
                \_ ->
                    lose 3 (playedOn [ 1, 2 ])
                        |> History.reset 3
                        |> winOn 3
                        |> History.stats { today = 3 }
                        |> (\s -> ( s.played, s.won, s.streak ))
                        |> Expect.equal ( 3, 2, 0 )
            , test "a game from the archive does not start to count" <|
                \_ ->
                    History.addGuess { today = 9 } (Daily 2) (Validate.secretWord 2) History.empty
                        |> History.reset 2
                        |> History.addGuess { today = 9 } (Daily 2) (Validate.secretWord 2)
                        |> History.stats { today = 9 }
                        |> .played
                        |> Expect.equal 0
            , test "not while the game is in progress, not even one played again" <|
                \_ ->
                    let
                        start day =
                            History.addGuess { today = 9 } (Daily day) "ZUPPA"

                        history =
                            playedOn [ 1, 2 ] |> History.reset 2 |> start 2 |> start 3 |> start 9
                    in
                    ( List.filter (\day -> History.canReplay day history) [ 1, 2, 3, 4, 9 ]
                    , List.filter (\day -> History.reset day history /= history) [ 1, 2, 3, 4, 9 ]
                    )
                        |> Expect.equal ( [ 1 ], [ 1 ] )
            , test "survives being saved" <|
                \_ ->
                    let
                        history =
                            History.reset 1 (playedOn [ 1, 2 ])
                    in
                    History.encode history
                        |> Decode.decodeValue History.decoder
                        |> Expect.equal (Ok history)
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


parle : String
parle =
    "{\"currentStreak\":4,\"maxStreak\":60,\"guesses\":{\"1\":1,\"2\":16,\"3\":92,\"4\":86,\"5\":74,\"6\":37,\"fail\":10},\"winPercentage\":97,\"gamesPlayed\":316,\"gamesWon\":306,\"averageGuesses\":4}"


import_ : Int -> String -> History -> History
import_ day text history =
    History.importedFrom { today = day } text
        |> Maybe.map (\imported -> History.import_ imported history)
        |> Maybe.withDefault history


lose : Int -> History -> History
lose day history =
    List.repeat Game.maxGuesses "ZUPPA"
        |> List.foldl (History.addGuess { today = day } (Daily day)) history


playedOn : List Int -> History
playedOn =
    List.foldl winOn History.empty


winOn : Int -> History -> History
winOn day =
    History.addGuess { today = day } (Daily day) (Validate.secretWord day)
