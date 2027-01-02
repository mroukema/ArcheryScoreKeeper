port module Ports exposing (closeMenu, continueTyping, download, keepUnreadable, leaveMenu, menuChanged, openMenu, pageChanged, pickFile, pickedFile, replacePage, roundsChanged, saveFailed, saveRounds, saveTheme, themeChanged)

{-| Everything that needs the JavaScript in index.html.
-}


{-| Store all rounds, as JSON. They are handed back in the flags on startup.
-}
port saveRounds : String -> Cmd msg


{-| The browser refused to store the rounds.
-}
port saveFailed : (() -> msg) -> Sub msg


{-| Another tab stored different rounds.
-}
port roundsChanged : (String -> msg) -> Sub msg


{-| Show and store whether the app is light or dark.
-}
port saveTheme : String -> Cmd msg


{-| Another tab chose a different one.
-}
port themeChanged : (String -> msg) -> Sub msg


{-| Set aside stored rounds that could not be read, so that saving does not
overwrite the only copy.
-}
port keepUnreadable : String -> Cmd msg


{-| The part of the address from the # on. It says which page is open, so that
the back button and reloading work.
-}
port pageChanged : (String -> msg) -> Sub msg


{-| Go to another page, without leaving the current one in the history.
-}
port replacePage : String -> Cmd msg


{-| The open menu is a step in the history, so that the back button closes it.
-}
port openMenu : () -> Cmd msg


{-| Go back to before it was opened.
-}
port closeMenu : () -> Cmd msg


{-| Go to another page, which takes the place of the menu in the history.
-}
port leaveMenu : String -> Cmd msg


{-| Whether it is open at this step in the history.
-}
port menuChanged : (Bool -> msg) -> Sub msg


{-| Go to the text field with this id, at the end of its text.
-}
port continueTyping : String -> Cmd msg


{-| Offer a file to the user.
-}
port download : { name : String, contents : String } -> Cmd msg


{-| Ask the user for a file. Nothing is picked if they change their mind.
-}
port pickFile : () -> Cmd msg


{-| What the picked file contains.
-}
port pickedFile : (String -> msg) -> Sub msg
