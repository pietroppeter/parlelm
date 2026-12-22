module Validate exposing (isParola, secretWord)

import Array exposing (Array)
import Parole exposing (parole, segrete)
import Set exposing (Set)


secrets : Array String
secrets =
    Array.fromList segrete


dictionary : Set String
dictionary =
    Set.fromList parole



-- The secret word of a given day (days are counted from Parole.inizio).
-- Once the list is over, it starts again from the beginning.


secretWord : Int -> String
secretWord day =
    Array.get (modBy (Array.length secrets) day) secrets
        |> Maybe.withDefault "ossap"
        |> String.toUpper


isParola : String -> Bool
isParola w =
    Set.member (String.toLower w) dictionary
