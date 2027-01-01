port module Ports exposing (saveScorecard)

{-| Store the JSON encoded scorecard. It is handed back as the flags on startup.
-}


port saveScorecard : String -> Cmd msg
