module Pages.Dashboard.Test exposing (all)

import App.Types exposing (Language(..))
import AssocList as Dict
import Backend.Components.Model exposing (HealthCenterData)
import Backend.Dashboard.Model exposing (CatchmentArea, PregnancyRecord)
import Date
import Expect
import Pages.Dashboard.Model exposing (Dashboard(..), Filter, FilterKey(..), FilterOption(..), emptyModel)
import Pages.Dashboard.Utils exposing (exportFileName, filtersFor, programRecords, programScopeName, programScopeNames, selectFilter)
import Test exposing (Test, describe, test)
import Time exposing (Month(..))


all : Test
all =
    describe "Pages.Dashboard"
        [ exportFileNameTest
        , filtersTest
        , programRecordsTest
        , programScopeTest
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


{-| The banner and the export name what the Program figures count.
-}
programScopeTest : Test
programScopeTest =
    let
        banner location site =
            programScopeName English (programScopeNames location site)
    in
    describe "Program banner"
        [ test "With neither selected, it reads Program-Level" <|
            \_ -> Expect.equal "Program-Level" (banner OptionAll OptionAll)
        , test "With an area selected, it names the area" <|
            \_ -> Expect.equal "nemba" (banner (OptionCatchmentArea nemba) OptionAll)
        , test "With a site in the selected area, it names both" <|
            \_ -> Expect.equal "Gisenyi (nemba)" (banner (OptionCatchmentArea nemba) (OptionHealthCenter gisenyi))
        , test "With a site picked while Location is All, it names the site" <|
            \_ -> Expect.equal "Gisenyi" (banner OptionAll (OptionHealthCenter gisenyi))
        , test "The names run area first" <|
            \_ -> Expect.equal [ "nemba", "Gisenyi" ] (programScopeNames (OptionCatchmentArea nemba) (OptionHealthCenter gisenyi))
        ]


exportFileNameTest : Test
exportFileNameTest =
    let
        day =
            Date.fromCalendarDate 2026 Oct 20

        programFile location site =
            exportFileName Program (programScopeNames location site) "month" day
    in
    describe "exportFileName"
        [ test "The Program export with neither selected names neither" <|
            \_ -> Expect.equal "healthystart-program-month-2026-10-20.csv" (programFile OptionAll OptionAll)
        , test "The Program export names the selected area" <|
            \_ -> Expect.equal "healthystart-program-nemba-month-2026-10-20.csv" (programFile (OptionCatchmentArea nemba) OptionAll)
        , test "The Program export names the area, then the site" <|
            \_ -> Expect.equal "healthystart-program-nemba-gisenyi-month-2026-10-20.csv" (programFile (OptionCatchmentArea nemba) (OptionHealthCenter gisenyi))
        , test "The Program export names a site picked while Location is All" <|
            \_ -> Expect.equal "healthystart-program-gisenyi-month-2026-10-20.csv" (programFile OptionAll (OptionHealthCenter gisenyi))
        , test "The Facility export names the site, a word per dash" <|
            \_ -> Expect.equal "healthystart-facility-nyange-ii-ultrasound-2026-10-20.csv" (exportFileName Facility [ "Nyange II" ] "ultrasound" day)
        , test "Characters a file system may refuse become dashes, letters with accents stay" <|
            \_ ->
                Expect.equal "healthystart-program-kibé-a-b-c-d-e-f-g-h-i-month-2026-10-20.csv"
                    (exportFileName Program [ "Kibé A/B\\C:D*E?F\"G<H>I|" ] "month" day)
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
