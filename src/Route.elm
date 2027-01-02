module Route exposing (accessoriesUrl, arrowsUrl, bowsUrl, buildUrl, editUrl, finishedUrl, homeUrl, newRoundUrl, numberedUrl, roundPrefix, roundUrl, settingsUrl)

{-| The addresses of the pages. They are the part from the # on.
-}


roundPrefix : String
roundPrefix =
    "#round/"


roundUrl : String -> String
roundUrl id =
    roundPrefix ++ id


homeUrl : String
homeUrl =
    "#"


finishedUrl : String
finishedUrl =
    "#finished"


settingsUrl : String
settingsUrl =
    "#settings"


newRoundUrl : String
newRoundUrl =
    "#new"


arrowsUrl : String
arrowsUrl =
    "#arrows"


bowsUrl : String
bowsUrl =
    "#bows"


accessoriesUrl : String
accessoriesUrl =
    "#accessories"


numberedUrl : String -> String
numberedUrl id =
    arrowsUrl ++ "/" ++ id


buildUrl : String
buildUrl =
    "#build"


editUrl : String -> String
editUrl id =
    buildUrl ++ "/" ++ id
