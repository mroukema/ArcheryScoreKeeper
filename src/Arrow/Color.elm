module Arrow.Color exposing (ArrowColor, all, decoder, encode, name, onTop, toCss, toRgb, white)

{-| The color of a numbered arrow, for instance that of its nock or fletching.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type ArrowColor
    = Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Purple
    | Pink
    | Black
    | White


all : List ArrowColor
all =
    [ Red, Orange, Yellow, Green, Blue, Purple, Pink, Black, White ]


{-| What arrows without a color look like.
-}
white : ArrowColor
white =
    White


name : ArrowColor -> String
name color =
    case color of
        Red ->
            "Red"

        Orange ->
            "Orange"

        Yellow ->
            "Yellow"

        Green ->
            "Green"

        Blue ->
            "Blue"

        Purple ->
            "Purple"

        Pink ->
            "Pink"

        Black ->
            "Black"

        White ->
            "White"


toRgb : ArrowColor -> ( Int, Int, Int )
toRgb color =
    case color of
        Red ->
            ( 200, 16, 46 )

        Orange ->
            ( 255, 149, 0 )

        Yellow ->
            ( 255, 224, 50 )

        Green ->
            ( 20, 128, 60 )

        Blue ->
            ( 24, 90, 219 )

        Purple ->
            ( 128, 40, 190 )

        Pink ->
            ( 255, 130, 190 )

        Black ->
            ( 25, 25, 25 )

        White ->
            ( 255, 255, 255 )


{-| Black or white, whichever can be read best on it.
-}
onTop : ArrowColor -> ArrowColor
onTop color =
    if List.member color [ Orange, Yellow, Pink, White ] then
        Black

    else
        White


toCss : ArrowColor -> String
toCss color =
    let
        ( red, green, blue ) =
            toRgb color
    in
    "rgb(" ++ String.join "," (List.map String.fromInt [ red, green, blue ]) ++ ")"


encode : ArrowColor -> Encode.Value
encode color =
    Encode.string (String.toLower (name color))


decoder : Decoder ArrowColor
decoder =
    Decode.string
        |> Decode.andThen
            (\id ->
                case List.filter (\color -> String.toLower (name color) == id) all of
                    color :: _ ->
                        Decode.succeed color

                    [] ->
                        Decode.fail ("Unknown color " ++ id)
            )
