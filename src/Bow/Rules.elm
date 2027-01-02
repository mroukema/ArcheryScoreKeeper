module Bow.Rules exposing (BowRules, any, decoder, describe, encode, isInOrder, problems)

{-| Which bows may be used in a prescribed round.
-}

import Arrow.Part as ArrowPart exposing (PartType)
import Bow exposing (Measure)
import Bow.Accessory as Accessory
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| A bow has to meet all of the criteria. A draw weight that is exactly the
limit is allowed. Without categories all are allowed, otherwise the one of the
bow has to be, or count as, one of them. Accessories
that are, or count as, one of the `forbidden` types cannot be attached.
-}
type alias BowRules =
    { categories : List PartType
    , minDrawWeight : Maybe Measure
    , maxDrawWeight : Maybe Measure
    , forbidden : List PartType
    }


any : BowRules
any =
    { categories = [], minDrawWeight = Nothing, maxDrawWeight = Nothing, forbidden = [] }


{-| Draw weights in different units are hardly ever exactly the same.
-}
isMore : Measure -> Measure -> Bool
isMore limit measure =
    Bow.toPounds measure > Bow.toPounds limit + 0.05


{-| Whether any draw weight is within both limits.
-}
isInOrder : Maybe Measure -> Maybe Measure -> Bool
isInOrder least most =
    not (Maybe.withDefault False (Maybe.map2 (\low high -> isMore high low) least most))


{-| Why the bow is not allowed, or nothing if it is. Something that is not
filled in does not meet a criterion for it.
-}
problems : BowRules -> Maybe Bow.Shot -> List String
problems rules maybeBow =
    case maybeBow of
        Nothing ->
            if rules == any then
                []

            else
                [ "no bow chosen" ]

        Just bow ->
            let
                wrongCategory =
                    case ( rules.categories, bow.category ) of
                        ( [], _ ) ->
                            []

                        ( allowed, Just used ) ->
                            if List.any (\required -> ArrowPart.accepts required used) allowed then
                                []

                            else
                                [ String.toLower used.name ++ " is not allowed" ]

                        ( _, Nothing ) ->
                            [ "category not filled in" ]

                isBeyond compare limit =
                    Maybe.withDefault False (Maybe.map2 compare limit bow.drawWeight)

                wrongWeight =
                    if rules.minDrawWeight == Nothing && rules.maxDrawWeight == Nothing then
                        []

                    else if bow.drawWeight == Nothing then
                        [ "draw weight not filled in" ]

                    else if isBeyond isMore rules.maxDrawWeight then
                        [ "draw weight too high" ]

                    else if isBeyond (\limit weight -> isMore weight limit) rules.minDrawWeight then
                        [ "draw weight too low" ]

                    else
                        []

                wrongAccessory accessory =
                    case ( rules.forbidden, accessory.kind ) of
                        ( [], _ ) ->
                            Nothing

                        ( _, Nothing ) ->
                            Just ("type of " ++ accessory.name ++ " not filled in")

                        ( forbidden, Just kind ) ->
                            if List.any (\type_ -> ArrowPart.accepts type_ kind) forbidden then
                                Just (accessory.name ++ " (" ++ String.toLower kind.name ++ ") is not allowed")

                            else
                                Nothing
            in
            wrongCategory ++ wrongWeight ++ List.filterMap wrongAccessory bow.accessories


{-| The criteria in words, empty if there are none.
-}
describe : BowRules -> List String
describe rules =
    (if List.isEmpty rules.categories then
        []

     else
        [ "bow: " ++ String.toLower (String.join " or " (List.map .name rules.categories)) ]
    )
        ++ (case ( rules.minDrawWeight, rules.maxDrawWeight ) of
                ( Just least, Just most ) ->
                    [ "draw weight from " ++ Bow.measureToString least ++ " to " ++ Bow.measureToString most ]

                ( Just least, Nothing ) ->
                    [ "draw weight of at least " ++ Bow.measureToString least ]

                ( Nothing, Just most ) ->
                    [ "draw weight up to " ++ Bow.measureToString most ]

                ( Nothing, Nothing ) ->
                    []
           )
        ++ (if List.isEmpty rules.forbidden then
                []

            else
                [ "not allowed on the bow: " ++ String.toLower (String.join " or " (List.map .name rules.forbidden)) ]
           )


encode : BowRules -> Encode.Value
encode rules =
    let
        limit =
            Maybe.map Bow.encodeMeasure >> Maybe.withDefault Encode.null
    in
    Encode.object
        [ ( "categories", Encode.list ArrowPart.encode rules.categories )
        , ( "minDrawWeight", limit rules.minDrawWeight )
        , ( "maxDrawWeight", limit rules.maxDrawWeight )
        , ( "forbiddenAccessories", Encode.list ArrowPart.encode rules.forbidden )
        ]


decoder : Decoder BowRules
decoder =
    let
        limit name =
            Decode.field name (Decode.nullable (Bow.measureDecoder Bow.DrawWeight))
    in
    Decode.map4 BowRules
        (Decode.field "categories" (Decode.list (ArrowPart.typeDecoder "bow category" Bow.builtInCategories)))
        (limit "minDrawWeight")
        (limit "maxDrawWeight")
        (Decoding.optional "forbiddenAccessories" (Decode.list Accessory.kindDecoder) [])
