module Game exposing
    ( Mode(..)
    , Outcome(..)
    , keyStatus
    , match
    , maxGuesses
    , outcome
    , shareText
    , solution
    , wordLength
    )

import Challenge
import Sharing exposing (Sharing)
import Validate
import Word exposing (MatchedChar(..), rematch)


type Mode
    = Daily Int
    | Custom String


type Outcome
    = Playing
    | Won Int
    | Lost


maxGuesses : Int
maxGuesses =
    6


wordLength : Int
wordLength =
    5


solution : Mode -> String
solution mode =
    case mode of
        Daily day ->
            Validate.secretWord day

        Custom word ->
            word


outcome : String -> List String -> Outcome
outcome secret guesses =
    if List.member secret guesses then
        Won (List.length guesses)

    else if List.length guesses >= maxGuesses then
        Lost

    else
        Playing


match : String -> String -> List MatchedChar
match secret guess =
    rematch (String.toList guess) (String.toList secret)



-- The status of a key is the "best" match found so far for its letter: if C is
-- Present in the first guess and Exact in the second one, the key is Exact.


keyStatus : List (List MatchedChar) -> Char -> MatchedChar
keyStatus guesses char =
    let
        improve matched best =
            case ( matched, best ) of
                ( _, Exact _ ) ->
                    best

                ( Exact c, _ ) ->
                    ifSame c (Exact char) best

                ( _, Present _ ) ->
                    best

                ( Present c, _ ) ->
                    ifSame c (Present char) best

                ( Missing c, _ ) ->
                    ifSame c (Missing char) best

                ( Unknown _, _ ) ->
                    best

        ifSame c new old =
            if c == char then
                new

            else
                old
    in
    List.foldl improve (Unknown char) (List.concat guesses)



-- SHARING


shareText : { baseUrl : String, today : Int, sharing : Sharing } -> Mode -> List String -> String
shareText { baseUrl, today, sharing } mode guesses =
    let
        secret =
            solution mode

        score =
            case outcome secret guesses of
                Won n ->
                    String.fromInt n

                _ ->
                    "X"

        ( title, url ) =
            case mode of
                Daily day ->
                    ( "Parlelm " ++ String.fromInt day
                    , if day == today then
                        baseUrl

                      else
                        baseUrl ++ "#giorno=" ++ String.fromInt day
                    )

                Custom word ->
                    ( "Parlelm sfida", Challenge.url baseUrl word )

        row guess =
            String.concat (List.map (emoji sharing) (match secret guess))
    in
    String.join "\n"
        ((title ++ " " ++ score ++ "/" ++ String.fromInt maxGuesses)
            :: List.map row guesses
            ++ (if sharing.hasLink then
                    [ url ]

                else
                    []
               )
        )


emoji : Sharing -> MatchedChar -> String
emoji sharing matched =
    case matched of
        Exact _ ->
            sharing.exact

        Present _ ->
            sharing.present

        _ ->
            sharing.missing
