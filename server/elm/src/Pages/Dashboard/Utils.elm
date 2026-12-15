module Pages.Dashboard.Utils exposing
    ( activeSites
    , dashboardSlug
    , defaultTrendKpi
    , drillDialogId
    , drillYears
    , exportFileName
    , filterKeySlug
    , filterLabel
    , filterOptionLabel
    , filterOptionValue
    , filtersFor
    , kpiBlockId
    , kpiById
    , monthLabels
    , programRecords
    , programScopeName
    , programScopeNames
    , selectFilter
    , selectedFilterValue
    , yearSelLabel
    )

import App.Types exposing (Language)
import AssocList as Dict exposing (Dict)
import Backend.Components.Model exposing (HealthCenterData, HealthCenterId)
import Backend.Dashboard.Model exposing (CatchmentArea, PregnancyRecord)
import Date
import Gizra.NominalDate exposing (NominalDate, formatYYYYMMDD)
import Maybe.Extra
import Pages.Components.Utils exposing (healthCentersByName)
import Pages.Dashboard.Model
    exposing
        ( Dashboard(..)
        , DashboardLabel(..)
        , Filter
        , FilterKey(..)
        , FilterOption(..)
        , Kpi
        , Model
        , TimePeriod(..)
        , YearSel(..)
        )
import Set
import Time exposing (Month(..))
import Translate exposing (TranslationId, translate)


{-| The intervention sites: the health centers handed over that hold at least
one record. Records are the cohort's pregnancies only.
-}
activeSites : List HealthCenterData -> List PregnancyRecord -> List HealthCenterData
activeSites healthCenters records =
    let
        withRecords =
            List.map .healthCenter records
                |> Set.fromList
    in
    List.filter (\healthCenter -> Set.member healthCenter.id withRecords) healthCenters


dashboardSlug : Dashboard -> String
dashboardSlug dashboard =
    case dashboard of
        Facility ->
            "facility"

        Program ->
            "program"


{-| The indicator the trend chart plots until the viewer picks another one.
-}
defaultTrendKpi : Dashboard -> String
defaultTrendKpi dashboard =
    case dashboard of
        Facility ->
            "ultrasound"

        Program ->
            "ultrasound-p"


{-| The years the drill down table and the year selector offer: from the
first cohort's enrolment year to this year, most recent first. Without that
date, only this year.
-}
drillYears : NominalDate -> Maybe NominalDate -> List Int
drillYears currentDate firstCohortDate =
    let
        currentYear =
            Date.year currentDate

        firstYear =
            Maybe.map (Date.year >> min currentYear) firstCohortDate
                |> Maybe.withDefault currentYear
    in
    List.range firstYear currentYear
        |> List.reverse


{-| The export file's name: dashboard, the names of what it counts, content and
day, like healthystart-program-nemba-gisenyi-month-2026-10-20.csv. Characters a
file system may refuse become dashes.
-}
exportFileName : Dashboard -> List String -> String -> NominalDate -> String
exportFileName dashboard names content date =
    let
        safe char =
            if String.contains (String.fromChar char) "/\\:*?\"<>|" || Char.toCode char < 32 then
                ' '

            else
                char

        nameWords =
            List.concatMap (String.toLower >> String.map safe >> String.words) names
    in
    String.join "-" (("healthystart" :: dashboardSlug dashboard :: nameWords) ++ [ content, formatYYYYMMDD date ]) ++ ".csv"


{-| The drill down dialog, which takes focus while it is open.
-}
drillDialogId : String
drillDialogId =
    "dashboard-drill-down"


{-| The block that opens an indicator's drill down, and takes focus back when
the drill down closes.
-}
kpiBlockId : Kpi -> String
kpiBlockId kpi =
    "kpi-block-" ++ kpi.id


filterKeySlug : FilterKey -> String
filterKeySlug key =
    case key of
        FilterLocation ->
            "location"

        FilterSite ->
            "site"

        FilterTime ->
            "time"


filterLabel : FilterKey -> TranslationId
filterLabel key =
    case key of
        FilterLocation ->
            Translate.Location

        FilterSite ->
            Translate.DashboardLabel InterventionSite

        FilterTime ->
            Translate.DashboardLabel Time


filterOptionLabel : Language -> FilterOption -> String
filterOptionLabel language option =
    case option of
        OptionAll ->
            translate language Translate.All

        OptionCatchmentArea area ->
            area.name

        OptionHealthCenter healthCenter ->
            healthCenter.name

        OptionPeriod period ->
            translate language <|
                case period of
                    PeriodMonth ->
                        Translate.MonthLabel

                    PeriodQuarter ->
                        Translate.DashboardLabel Quarter

                    PeriodWeek ->
                        Translate.DashboardLabel Week

                    PeriodYear ->
                        Translate.YearLabel


{-| The `value` of a dropdown option, unique within its filter, so the viewer's
pick maps back to the option.
-}
filterOptionValue : FilterOption -> String
filterOptionValue option =
    case option of
        OptionAll ->
            "all"

        OptionCatchmentArea area ->
            "catchment-area-" ++ String.fromInt area.id

        OptionHealthCenter healthCenter ->
            "health-center-" ++ String.fromInt healthCenter.id

        OptionPeriod period ->
            case period of
                PeriodMonth ->
                    "month"

                PeriodQuarter ->
                    "quarter"

                PeriodWeek ->
                    "week"

                PeriodYear ->
                    "year"


{-| The filter dropdowns, given the sites from `activeSites`. Facility lists
them and selects the first. Program adds Location: the areas holding a site;
Site then keeps the selected area's.
-}
filtersFor : Dashboard -> List CatchmentArea -> List HealthCenterData -> Model -> List Filter
filtersFor dashboard catchmentAreas sites model =
    let
        siteOptions inSite =
            healthCentersByName sites
                |> List.filter (.id >> inSite)
                |> List.map OptionHealthCenter

        timeFilter =
            Filter FilterTime
                (List.map OptionPeriod [ PeriodWeek, PeriodMonth, PeriodQuarter, PeriodYear ])
                (OptionPeriod PeriodMonth)
    in
    case dashboard of
        Facility ->
            let
                options =
                    siteOptions (always True)
            in
            [ Filter FilterSite options (List.head options |> Maybe.withDefault OptionAll)
            , timeFilter
            ]

        Program ->
            let
                siteIds =
                    List.map .id sites

                areaOptions =
                    List.filter (.healthCenters >> List.any (\id -> List.member id siteIds)) catchmentAreas
                        |> List.sortBy (.name >> String.toLower)
                        |> List.map OptionCatchmentArea

                locationFilter =
                    Filter FilterLocation (OptionAll :: areaOptions) OptionAll
            in
            [ locationFilter
            , Filter FilterSite (OptionAll :: siteOptions (inLocation (selectedFilterValue model locationFilter))) OptionAll
            , timeFilter
            ]


{-| Whether a health center belongs to a Location option. "All" holds every
health center.
-}
inLocation : FilterOption -> HealthCenterId -> Bool
inLocation location healthCenter =
    case location of
        OptionCatchmentArea area ->
            List.member healthCenter area.healthCenters

        _ ->
            True


kpiById : List Kpi -> String -> Maybe Kpi
kpiById kpis id =
    List.filter (\kpi -> kpi.id == id) kpis
        |> List.head


{-| Short month names, in the order the chart and the drill down table use.
-}
monthLabels : Language -> List String
monthLabels language =
    List.map (\month -> translate language (Translate.ResolveMonth True month))
        [ Jan, Feb, Mar, Apr, May, Jun, Jul, Aug, Sep, Oct, Nov, Dec ]


{-| The records the Program figures count: the selected site's, or else the
selected catchment area's, or else every record.
-}
programRecords : FilterOption -> FilterOption -> List PregnancyRecord -> List PregnancyRecord
programRecords location site =
    let
        counted healthCenter =
            case site of
                OptionHealthCenter selected ->
                    healthCenter == selected.id

                _ ->
                    inLocation location healthCenter
    in
    List.filter (.healthCenter >> counted)


{-| What the Program figures count, as the banner names it from
`programScopeNames`: the site in its area, the area or the site alone, or the
whole program.
-}
programScopeName : Language -> List String -> String
programScopeName language names =
    case names of
        [ areaName, siteName ] ->
            translate language (Translate.DashboardLabel (SiteInCatchmentArea siteName areaName))

        [ name ] ->
            name

        _ ->
            translate language (Translate.DashboardLabel ProgramLevel)


{-| The names of the selected catchment area and site, area first. Empty while
neither is selected.
-}
programScopeNames : FilterOption -> FilterOption -> List String
programScopeNames location site =
    List.filterMap
        (\option ->
            case option of
                OptionCatchmentArea area ->
                    Just area.name

                OptionHealthCenter healthCenter ->
                    Just healthCenter.name

                _ ->
                    Nothing
        )
        [ location, site ]


{-| Records the viewer's pick. A new Location drops the selected site when the
site is not in that area, so Site shows "All" again.
-}
selectFilter : FilterKey -> FilterOption -> Dict FilterKey FilterOption -> Dict FilterKey FilterOption
selectFilter key option selectedFilters =
    let
        withOption =
            Dict.insert key option selectedFilters
    in
    case ( key, Dict.get FilterSite selectedFilters ) of
        ( FilterLocation, Just (OptionHealthCenter healthCenter) ) ->
            if inLocation option healthCenter.id then
                withOption

            else
                Dict.remove FilterSite withOption

        _ ->
            withOption


{-| The option a filter shows: what the viewer picked while the filter still
offers it, or else its default.
-}
selectedFilterValue : Model -> Filter -> FilterOption
selectedFilterValue model filter =
    Dict.get filter.key model.selectedFilters
        |> Maybe.Extra.filter (\option -> List.member option filter.options)
        |> Maybe.withDefault filter.selected


yearSelLabel : Language -> YearSel -> String
yearSelLabel language selection =
    case selection of
        AllYears ->
            translate language Translate.All

        Year year ->
            String.fromInt year
