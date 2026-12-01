module Pages.Dashboard.Test exposing (all)

import App.Types exposing (Language(..))
import AssocList as Dict
import Backend.Components.Model exposing (HealthCenterData)
import Backend.Dashboard.Model exposing (CatchmentArea, PregnancyRecord)
import Date
import Expect
import Pages.Dashboard.Model exposing (Dashboard(..), Filter, FilterKey(..), FilterOption(..), emptyModel)
import Pages.Dashboard.Utils exposing (activeSites, exportFileName, filtersFor, programRecords, programScopeName, programScopeNames, selectFilter, selectedFilterValue)
import Test exposing (Test, describe, test)
import Time exposing (Month(..))


all : Test
all =
    describe "Pages.Dashboard"
        [ activeSitesTest
        , exportFileNameTest
        , facilityFiltersTest
        , filtersTest
        , programRecordsTest
        , programScopeTest
        , selectFilterTest
        , selectionFallbackTest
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


{-| Kibuye is handed over but holds no record, so it is not an intervention
site.
-}
kibuye : HealthCenterData
kibuye =
    HealthCenterData 4 "Kibuye"


{-| Nemba holds Nyange and Gisenyi; Ruli holds Ruli. Empty holds a health
center that is not handed over, and Kibuye one without records, so Location
leaves both out.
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


kibuyeArea : CatchmentArea
kibuyeArea =
    CatchmentArea 13 "Kibuye" [ 4 ]


{-| Records at every handed health center but Kibuye, and at one not handed.
-}
records : List PregnancyRecord
records =
    List.map record [ 3, 1, 2, 2, 99 ]


handed : List HealthCenterData
handed =
    [ ruli, kibuye, nyange, gisenyi ]


programFiltersWith : List PregnancyRecord -> List ( FilterKey, FilterOption ) -> List Filter
programFiltersWith pregnancies selected =
    filtersFor Program
        [ ruliArea, emptyArea, kibuyeArea, nemba ]
        (activeSites handed pregnancies)
        { emptyModel | selectedFilters = Dict.fromList selected }


programFilters : FilterOption -> List Filter
programFilters location =
    programFiltersWith records [ ( FilterLocation, location ) ]


facilityFiltersWith : List HealthCenterData -> List PregnancyRecord -> List ( FilterKey, FilterOption ) -> List Filter
facilityFiltersWith healthCenters pregnancies selected =
    filtersFor Facility
        []
        (activeSites healthCenters pregnancies)
        { emptyModel | selectedFilters = Dict.fromList selected }


{-| The option a filter shows, as the dropdown selects it.
-}
shownOf : FilterKey -> List ( FilterKey, FilterOption ) -> List Filter -> Maybe FilterOption
shownOf key selected =
    List.filter (\filter -> filter.key == key)
        >> List.head
        >> Maybe.map (selectedFilterValue { emptyModel | selectedFilters = Dict.fromList selected })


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


activeSitesTest : Test
activeSitesTest =
    describe "activeSites"
        [ test "Lists the handed health centers holding a record" <|
            \_ -> Expect.equal [ ruli, nyange, gisenyi ] (activeSites handed records)
        , test "A restricted list keeps only its own health centers with records" <|
            \_ -> Expect.equal [ gisenyi ] (activeSites [ kibuye, gisenyi ] records)
        , test "No records, no site" <|
            \_ -> Expect.equal [] (activeSites handed [])
        ]


facilityFiltersTest : Test
facilityFiltersTest =
    let
        siteFilter healthCenters pregnancies =
            facilityFiltersWith healthCenters pregnancies []
                |> List.filter (\filter -> filter.key == FilterSite)
                |> List.head
    in
    describe "filtersFor Facility"
        [ test "Intervention Site lists the sites with records, by name, and selects the first" <|
            \_ ->
                siteFilter handed records
                    |> Expect.equal (Just (Filter FilterSite (List.map OptionHealthCenter [ gisenyi, nyange, ruli ]) (OptionHealthCenter gisenyi)))
        , test "A restricted user sees only their sites with records" <|
            \_ ->
                siteFilter [ kibuye, ruli ] records
                    |> Maybe.map .options
                    |> Expect.equal (Just [ OptionHealthCenter ruli ])
        , test "Without records, Intervention Site offers nothing" <|
            \_ ->
                siteFilter handed []
                    |> Maybe.map .options
                    |> Expect.equal (Just [])
        ]


filtersTest : Test
filtersTest =
    describe "filtersFor Program"
        [ test "Location lists the areas holding a site with records, by name" <|
            \_ ->
                programFilters OptionAll
                    |> optionsOf FilterLocation
                    |> Expect.equal [ OptionAll, OptionCatchmentArea nemba, OptionCatchmentArea ruliArea ]
        , test "With no area selected, Site lists every site with records" <|
            \_ ->
                programFilters OptionAll
                    |> optionsOf FilterSite
                    |> Expect.equal (OptionAll :: List.map OptionHealthCenter [ gisenyi, nyange, ruli ])
        , test "With an area selected, Site lists only its sites with records" <|
            \_ ->
                programFilters (OptionCatchmentArea nemba)
                    |> optionsOf FilterSite
                    |> Expect.equal (OptionAll :: List.map OptionHealthCenter [ gisenyi, nyange ])
        , test "Without records, Location and Site offer only All" <|
            \_ ->
                programFiltersWith [] []
                    |> List.filter (\filter -> filter.key /= FilterTime)
                    |> List.map .options
                    |> Expect.equal [ [ OptionAll ], [ OptionAll ] ]
        ]


programRecordsTest : Test
programRecordsTest =
    let
        healthCentersOf location site =
            programRecords location site (List.map record [ 1, 2, 3, 4 ])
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


{-| A pick the filter no longer offers shows the default instead.
-}
selectionFallbackTest : Test
selectionFallbackTest =
    describe "Selection fallback"
        [ test "Facility: a site without records falls back to the first site" <|
            \_ ->
                let
                    selected =
                        [ ( FilterSite, OptionHealthCenter kibuye ) ]
                in
                facilityFiltersWith handed records selected
                    |> shownOf FilterSite selected
                    |> Expect.equal (Just (OptionHealthCenter gisenyi))
        , test "Facility: a site still listed stays selected" <|
            \_ ->
                let
                    selected =
                        [ ( FilterSite, OptionHealthCenter ruli ) ]
                in
                facilityFiltersWith handed records selected
                    |> shownOf FilterSite selected
                    |> Expect.equal (Just (OptionHealthCenter ruli))
        , test "Program: an area without sites falls back to All, and Site lists every site" <|
            \_ ->
                let
                    selected =
                        [ ( FilterLocation, OptionCatchmentArea kibuyeArea ) ]

                    filters =
                        programFiltersWith records selected
                in
                Expect.equal
                    ( Just OptionAll, OptionAll :: List.map OptionHealthCenter [ gisenyi, nyange, ruli ] )
                    ( shownOf FilterLocation selected filters, optionsOf FilterSite filters )
        , test "Program: a site outside the selected area's list falls back to All" <|
            \_ ->
                let
                    selected =
                        [ ( FilterLocation, OptionCatchmentArea nemba ), ( FilterSite, OptionHealthCenter ruli ) ]
                in
                programFiltersWith records selected
                    |> shownOf FilterSite selected
                    |> Expect.equal (Just OptionAll)
        ]
