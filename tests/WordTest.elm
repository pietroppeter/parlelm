module WordTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Word exposing (MatchedChar(..), finder, rematch)


toMatched : List Char -> List Char -> List MatchedChar
toMatched matchStatus chars =
    List.map2
        (\m c ->
            case m of
                'e' ->
                    Exact c

                'p' ->
                    Present c

                _ ->
                    Missing c
        )
        matchStatus
        chars


suite : Test
suite =
    let
        testMatch g s e =
            let
                guess =
                    String.toList g

                solution =
                    String.toList s

                expect =
                    String.toList e
            in
            test (g ++ "-" ++ s ++ "=" ++ e) <|
                \_ ->
                    Expect.equal (rematch guess solution) (toMatched expect guess)
    in
    describe "Wordle Match Logic"
        [ describe "MatchExact"
            [ testMatch "FURBA" "BUFFA" "pe.pe"
            , testMatch "BABBA" "CACCA" ".e..e"
            , testMatch "BAA" "CCB" "p.."
            , testMatch "SMAL" "Soooosoos" "e..."
            , testMatch "LLxxx" "yyLLL" "pp..."
            , testMatch "yyLLL" "LLxxx" "..pp."
            , testMatch "AxyA" "zAAw" "p..p"

            -- Pattern longer than solution is not supported by rematch
            -- , testMatch "longer" "smal" "p....."
            -- , testMatch "ABB" "AA" "e.."
            ]
        , describe "finding"
            [ test "B in FuRbBo" <|
                \_ ->
                    Expect.equal
                        (finder 'B' [ Missing 'F', Exact 'U', Missing 'R', Exact 'B', Missing 'B', Missing 'O' ] [ 'F', 'U', 'R', 'B', 'B', 'O' ])
                        ( Present 'B', [ Missing 'F', Exact 'U', Missing 'R', Exact 'B', Present 'B', Missing 'O' ] )
            , test "B in Rbbo" <|
                \_ ->
                    Expect.equal
                        (finder 'B' [ Missing 'R', Exact 'B', Present 'B', Missing 'O' ] [ 'R', 'B', 'B', 'O' ])
                        ( Missing 'B', [ Missing 'R', Exact 'B', Present 'B', Missing 'O' ] )
            , test "finding F(URBA) in (B)UFFA" <|
                \_ ->
                    Expect.equal
                        (finder 'F' [ Exact 'U', Missing 'F', Missing 'F', Exact 'A' ] [ 'U', 'F', 'F', 'A' ])
                        ( Present 'F', [ Exact 'U', Present 'F', Missing 'F', Exact 'A' ] )
            ]
        ]
