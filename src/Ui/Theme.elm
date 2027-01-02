module Ui.Theme exposing (Theme(..), all, fromId, id, name)

{-| Whether the app is light or dark. This is kept for each device, so it is not part
of the data that is exported.
-}


{-| `Auto` is like the rest of the device.
-}
type Theme
    = Auto
    | Light
    | Dark


all : List Theme
all =
    [ Auto, Light, Dark ]


name : Theme -> String
name theme =
    case theme of
        Auto ->
            "Auto"

        Light ->
            "Light"

        Dark ->
            "Dark"


{-| How it is stored. index.html uses these too.
-}
id : Theme -> String
id =
    name >> String.toLower


{-| Anything unknown is `Auto`.
-}
fromId : String -> Theme
fromId stored =
    List.filter (\theme -> id theme == stored) all
        |> List.head
        |> Maybe.withDefault Auto
