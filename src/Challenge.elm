module Challenge exposing (decode, encode, url)

{-| A custom game travels inside a link. The word is lightly scrambled so that it
cannot be read at a glance: this is no protection against a determined cheater.
-}


shifts : List Int
shifts =
    [ 7, 19, 3, 11, 23 ]


url : String -> String -> String
url baseUrl word =
    baseUrl ++ "#sfida=" ++ encode word


encode : String -> String
encode word =
    String.toList (String.toUpper word)
        |> List.map2 rotate shifts
        |> String.fromList
        |> String.reverse
        |> String.toLower


decode : String -> Maybe String
decode code =
    if String.length code == List.length shifts && String.all Char.isAlpha code then
        String.toList (String.reverse (String.toUpper code))
            |> List.map2 (\n -> rotate -n) shifts
            |> String.fromList
            |> Just

    else
        Nothing


rotate : Int -> Char -> Char
rotate n char =
    Char.fromCode (65 + modBy 26 (Char.toCode char - 65 + n))
