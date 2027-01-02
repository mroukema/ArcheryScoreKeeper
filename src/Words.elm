module Words exposing (fileDate, isOrAre, oneDecimal, originalName, plural, roundName, startedAt)

{-| How rounds, numbers and times are written.
-}

import Round exposing (Kind(..), Record)
import Time exposing (Posix)


{-| What the shooter calls it, or else what it was started as.
-}
roundName : Record -> String
roundName record =
    if record.name == "" then
        originalName record

    else
        record.name


originalName : Record -> String
originalName record =
    case record.kind of
        Free ->
            "Free shoot"

        Prescribed format ->
            format.name


{-| When the round was started, and as what if it was renamed.
-}
startedAt : Time.Zone -> Record -> String
startedAt zone record =
    let
        time =
            case record.started of
                Just started ->
                    describeTime zone started

                Nothing ->
                    "Earlier round"
    in
    if record.name == "" then
        time

    else
        originalName record ++ "  ·  " ++ time


isOrAre : Int -> String
isOrAre count =
    if count == 1 then
        "is "

    else
        "are "


plural : Int -> String -> String
plural count noun =
    String.fromInt count
        ++ " "
        ++ (if count == 1 then
                noun

            else if String.endsWith "ory" noun then
                String.dropRight 1 noun ++ "ies"

            else
                noun ++ "s"
           )


oneDecimal : Float -> String
oneDecimal number =
    let
        tenths =
            round (number * 10)
    in
    String.fromInt (tenths // 10) ++ "." ++ String.fromInt (modBy 10 tenths)


describeTime : Time.Zone -> Posix -> String
describeTime zone time =
    String.fromInt (Time.toDay zone time)
        ++ " "
        ++ Tuple.second (month zone time)
        ++ " "
        ++ String.fromInt (Time.toYear zone time)
        ++ ", "
        ++ twoDigits (Time.toHour zone time)
        ++ ":"
        ++ twoDigits (Time.toMinute zone time)


{-| For file names, so that they sort by date.
-}
fileDate : Time.Zone -> Posix -> String
fileDate zone time =
    String.join "-"
        [ String.fromInt (Time.toYear zone time)
        , twoDigits (Tuple.first (month zone time))
        , twoDigits (Time.toDay zone time)
        ]


twoDigits : Int -> String
twoDigits number =
    String.padLeft 2 '0' (String.fromInt number)


month : Time.Zone -> Posix -> ( Int, String )
month zone time =
    case Time.toMonth zone time of
        Time.Jan ->
            ( 1, "Jan" )

        Time.Feb ->
            ( 2, "Feb" )

        Time.Mar ->
            ( 3, "Mar" )

        Time.Apr ->
            ( 4, "Apr" )

        Time.May ->
            ( 5, "May" )

        Time.Jun ->
            ( 6, "Jun" )

        Time.Jul ->
            ( 7, "Jul" )

        Time.Aug ->
            ( 8, "Aug" )

        Time.Sep ->
            ( 9, "Sep" )

        Time.Oct ->
            ( 10, "Oct" )

        Time.Nov ->
            ( 11, "Nov" )

        Time.Dec ->
            ( 12, "Dec" )
