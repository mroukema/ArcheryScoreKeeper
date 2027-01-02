module Round.Note exposing (Part(..), mention, parse, removedShot)

{-| What the shooter wrote about an end. It is plain text, in which `@1` is the first
shot of the end, `@2` the second and so on.
-}


type Part
    = Words String
    | Shot Int


{-| The parts of a line. A number that no shot has is just text, and so is one in the
middle of a word, such as in an address.
-}
parse : Int -> String -> List Part
parse shots line =
    case String.split "@" line of
        first :: rest ->
            List.foldl (addPart shots) [ Words first ] rest
                |> List.filter ((/=) (Words ""))
                |> List.reverse

        [] ->
            []


{-| The parts so far have the last one first. The new text is what follows an @.
-}
addPart : Int -> String -> List Part -> List Part
addPart shots content before =
    let
        digits =
            leadingDigits content

        after =
            String.dropLeft (String.length digits) content

        startsWord =
            case before of
                (Words previous) :: _ ->
                    not (endsIn Char.isAlphaNum (String.right 1 previous))

                _ ->
                    True

        plain =
            case before of
                (Words previous) :: others ->
                    Words (previous ++ "@" ++ content) :: others

                _ ->
                    Words ("@" ++ content) :: before
    in
    case String.toInt digits of
        Just number ->
            if startsWord && number >= 1 && number <= shots && not (endsIn Char.isAlphaNum (String.left 1 after)) then
                Words after :: Shot number :: before

            else
                plain

        Nothing ->
            plain


endsIn : (Char -> Bool) -> String -> Bool
endsIn isKind character =
    character /= "" && String.all isKind character


leadingDigits : String -> String
leadingDigits content =
    case String.uncons content of
        Just ( first, rest ) ->
            if Char.isDigit first then
                String.cons first (leadingDigits rest)

            else
                ""

        Nothing ->
            ""


{-| Start a remark about a shot, on a line of its own. Shots that are named right after
each other share a line.
-}
mention : Int -> String -> String
mention number note =
    let
        shot =
            "@" ++ String.fromInt number ++ " "

        written =
            String.trimRight note

        lastLine =
            List.head (List.reverse (String.lines written)) |> Maybe.withDefault ""

        onlyShots =
            List.all
                (\part ->
                    case part of
                        Shot _ ->
                            True

                        Words content ->
                            String.trim content == ""
                )
                (parse many lastLine)
    in
    if written == "" then
        shot

    else if onlyShots && not (String.endsWith "\n" note) then
        written ++ " " ++ shot

    else
        written ++ "\n" ++ shot


{-| More than the shots of any end.
-}
many : Int
many =
    99


{-| Without one of its shots, those after it move up. What was written about the shot
itself goes to the last place, as that is where it goes when it is placed again.
-}
removedShot : Int -> Int -> String -> String
removedShot removed shots note =
    let
        renumber part =
            case part of
                Words content ->
                    content

                Shot number ->
                    "@"
                        ++ String.fromInt
                            (if number == removed then
                                shots

                             else if number > removed then
                                number - 1

                             else
                                number
                            )
    in
    String.lines note
        |> List.map (parse shots >> List.map renumber >> String.concat)
        |> String.join "\n"
