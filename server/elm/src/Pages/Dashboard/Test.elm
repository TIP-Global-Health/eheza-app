module Pages.Dashboard.Test exposing (all)

import AssocList as Dict
import Backend.Components.Model exposing (HealthCenterData)
import Backend.Dashboard.Model exposing (CatchmentArea, PregnancyRecord)
import Expect
import Pages.Dashboard.Model exposing (Dashboard(..), Filter, FilterKey(..), FilterOption(..), emptyModel)
import Pages.Dashboard.Utils exposing (filtersFor, programRecords, selectFilter)
import Test exposing (Test, describe, test)


all : Test
all =
    describe "Pages.Dashboard"
        [ filtersTest
        , programRecordsTest
        , selectFilterTest
        ]


nyange : HealthCenterData
nyange =
    HealthCenterData 1 "Nyange"


gisenyi : HealthCenterData
gisenyi =
    HealthCenterData 2 "Gisenyi"


ruli : HealthCenterData
ruli =
    HealthCenterData 3 "Ruli"


{-| Nemba holds Nyange and Gisenyi; Ruli holds Ruli. Empty holds a health
center that is not handed over, so Location leaves it out.
-}
nemba : CatchmentArea
nemba =
    CatchmentArea 10 "nemba" [ 1, 2 ]


ruliArea : CatchmentArea
ruliArea =
    CatchmentArea 11 "Ruli" [ 3 ]


emptyArea : CatchmentArea
emptyArea =
    CatchmentArea 12 "Deleted" [ 99 ]


programFilters : FilterOption -> List Filter
programFilters location =
    filtersFor Program
        [ ruliArea, emptyArea, nemba ]
        [ ruli, nyange, gisenyi ]
        { emptyModel | selectedFilters = Dict.singleton FilterLocation location }


optionsOf : FilterKey -> List Filter -> List FilterOption
optionsOf key =
    List.filter (\filter -> filter.key == key)
        >> List.concatMap .options


record : Int -> PregnancyRecord
record healthCenterId =
    { healthCenter = healthCenterId
    , edd = Nothing
    , dateConcluded = Nothing
    , outcome = Nothing
    , deliveryLocation = Nothing
    , visits = []
    , ultrasounds = []
    , highRisk = False
    , preEclampsiaRisk = False
    , child = Nothing
    }


filtersTest : Test
filtersTest =
    describe "filtersFor Program"
        [ test "Location lists the areas holding a handed health center, by name" <|
            \_ ->
                programFilters OptionAll
                    |> optionsOf FilterLocation
                    |> Expect.equal [ OptionAll, OptionCatchmentArea nemba, OptionCatchmentArea ruliArea ]
        , test "With no area selected, Site lists every health center" <|
            \_ ->
                programFilters OptionAll
                    |> optionsOf FilterSite
                    |> Expect.equal (OptionAll :: List.map OptionHealthCenter [ gisenyi, nyange, ruli ])
        , test "With an area selected, Site lists only its health centers" <|
            \_ ->
                programFilters (OptionCatchmentArea nemba)
                    |> optionsOf FilterSite
                    |> Expect.equal (OptionAll :: List.map OptionHealthCenter [ gisenyi, nyange ])
        ]


programRecordsTest : Test
programRecordsTest =
    let
        records =
            List.map record [ 1, 2, 3, 4 ]

        healthCentersOf location site =
            programRecords location site records
                |> List.map .healthCenter
    in
    describe "programRecords"
        [ test "No filter counts every record" <|
            \_ -> Expect.equal [ 1, 2, 3, 4 ] (healthCentersOf OptionAll OptionAll)
        , test "An area counts its health centers' records" <|
            \_ -> Expect.equal [ 1, 2 ] (healthCentersOf (OptionCatchmentArea nemba) OptionAll)
        , test "A site counts its own records" <|
            \_ -> Expect.equal [ 2 ] (healthCentersOf (OptionCatchmentArea nemba) (OptionHealthCenter gisenyi))
        ]


selectFilterTest : Test
selectFilterTest =
    let
        withSite =
            Dict.singleton FilterSite (OptionHealthCenter nyange)
    in
    describe "selectFilter"
        [ test "A new area drops a site outside it" <|
            \_ ->
                selectFilter FilterLocation (OptionCatchmentArea ruliArea) withSite
                    |> Dict.get FilterSite
                    |> Expect.equal Nothing
        , test "A new area keeps a site inside it" <|
            \_ ->
                selectFilter FilterLocation (OptionCatchmentArea nemba) withSite
                    |> Dict.get FilterSite
                    |> Expect.equal (Just (OptionHealthCenter nyange))
        , test "All keeps the site" <|
            \_ ->
                selectFilter FilterLocation OptionAll withSite
                    |> Dict.get FilterSite
                    |> Expect.equal (Just (OptionHealthCenter nyange))
        ]
