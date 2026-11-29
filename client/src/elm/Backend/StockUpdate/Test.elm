module Backend.StockUpdate.Test exposing (all)

import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (..)
import Backend.Measurement.Model exposing (AhezaChild, AhezaMother, ImageUrl(..), StockUpdate, StockUpdateType(..), VillageStockManagementMeasurements)
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Backend.Person.Model exposing (Person)
import Backend.StockUpdate.Model exposing (DataForMonth, MonthYear, StockManagementData)
import Backend.StockUpdate.Utils exposing (generateStockManagementDataFromDistributions, resolveVillageStockManagementData)
import Date
import Expect exposing (Expectation, FloatingPointTolerance(..))
import Gizra.NominalDate exposing (NominalDate)
import RemoteData exposing (RemoteData(..), WebData)
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import TestFixtures exposing (testChild, testPerson)
import Time


{-| Helper to construct a StockUpdate with only the fields relevant to
balance calculations. All other fields get dummy values.
-}
makeStockUpdate :
    { dateRecorded : NominalDate
    , quantity : Int
    , updateType : StockUpdateType
    }
    -> StockUpdate
makeStockUpdate { dateRecorded, quantity, updateType } =
    { nurse = toEntityUuid "test-nurse"
    , dateMeasured = dateRecorded
    , updateType = updateType
    , quantity = quantity
    , dateRecorded = dateRecorded
    , dateExpires = Nothing
    , batchNumber = Nothing
    , supplier = Nothing
    , notes = Nothing
    , correctionReason = Nothing
    , healthCenter = toEntityUuid "test-hc"
    , deleted = False
    , shard = Nothing
    , village = Nothing
    , signature = ImageUrl ""
    }


{-| Shorthand for creating a date.
-}
date : Int -> Time.Month -> Int -> NominalDate
date year month day =
    Date.fromCalendarDate year month day


generateDataTest : Test
generateDataTest =
    let
        currentDate =
            date 2026 Time.Feb 15

        currentMonthYear =
            ( 2, 26 )

        lookupMonth monthYear data =
            Dict.get monthYear data
    in
    describe "generateStockManagementDataFromDistributions"
        [ test "no data - all balances are Nothing" <|
            \_ ->
                let
                    result =
                        generateStockManagementDataFromDistributions currentDate [] []
                in
                lookupMonth currentMonthYear result
                    |> Maybe.andThen .currentBalance
                    |> Expect.equal Nothing
        , test "initial stock setup only - balance equals received quantity" <|
            \_ ->
                let
                    stockUpdates =
                        [ makeStockUpdate
                            { dateRecorded = date 2026 Time.Feb 1
                            , quantity = 100
                            , updateType = UpdateReceivingSupplies
                            }
                        ]

                    result =
                        generateStockManagementDataFromDistributions currentDate [] stockUpdates
                in
                lookupMonth currentMonthYear result
                    |> Maybe.andThen .currentBalance
                    |> Expect.equal (Just 100)
        , test "stock minus distributions - balance decreases" <|
            \_ ->
                let
                    stockUpdates =
                        [ makeStockUpdate
                            { dateRecorded = date 2026 Time.Feb 1
                            , quantity = 100
                            , updateType = UpdateReceivingSupplies
                            }
                        ]

                    distributions =
                        [ { dateMeasured = date 2026 Time.Feb 5, distributedAmount = 30 }
                        , { dateMeasured = date 2026 Time.Feb 10, distributedAmount = 20 }
                        ]

                    result =
                        generateStockManagementDataFromDistributions currentDate distributions stockUpdates
                in
                lookupMonth currentMonthYear result
                    |> Maybe.andThen .currentBalance
                    |> Expect.equal (Just 50)
        , test "received and issued totals are correct for a month" <|
            \_ ->
                let
                    stockUpdates =
                        [ makeStockUpdate
                            { dateRecorded = date 2026 Time.Feb 1
                            , quantity = 50
                            , updateType = UpdateReceivingSupplies
                            }
                        , makeStockUpdate
                            { dateRecorded = date 2026 Time.Feb 10
                            , quantity = 30
                            , updateType = UpdateReceivingSupplies
                            }
                        ]

                    distributions =
                        [ { dateMeasured = date 2026 Time.Feb 3, distributedAmount = 15 }
                        ]

                    result =
                        generateStockManagementDataFromDistributions currentDate distributions stockUpdates

                    monthData =
                        lookupMonth currentMonthYear result
                in
                Expect.all
                    [ \_ ->
                        monthData
                            |> Maybe.map .received
                            |> Expect.equal (Just 80)
                    , \_ ->
                        monthData
                            |> Maybe.map .issued
                            |> Expect.equal (Just 15)
                    ]
                    ()
        , test "balance carries forward across months" <|
            \_ ->
                let
                    stockUpdates =
                        [ makeStockUpdate
                            { dateRecorded = date 2026 Time.Jan 5
                            , quantity = 100
                            , updateType = UpdateReceivingSupplies
                            }
                        ]

                    distributions =
                        [ { dateMeasured = date 2026 Time.Jan 10, distributedAmount = 40 } ]

                    result =
                        generateStockManagementDataFromDistributions currentDate distributions stockUpdates

                    janBalance =
                        lookupMonth ( 1, 26 ) result
                            |> Maybe.andThen .currentBalance

                    febStarting =
                        lookupMonth currentMonthYear result
                            |> Maybe.andThen .startingStock
                in
                Expect.all
                    [ \_ -> janBalance |> Expect.equal (Just 60)
                    , \_ -> febStarting |> Expect.equal (Just 60)
                    ]
                    ()
        , test "no stock updates means feature not activated - balances are Nothing" <|
            \_ ->
                let
                    distributions =
                        [ { dateMeasured = date 2026 Time.Feb 5, distributedAmount = 10 } ]

                    result =
                        generateStockManagementDataFromDistributions currentDate distributions []
                in
                lookupMonth currentMonthYear result
                    |> Maybe.andThen .currentBalance
                    |> Expect.equal Nothing
        , test "consumption average over 6 months" <|
            \_ ->
                let
                    stockUpdates =
                        [ makeStockUpdate
                            { dateRecorded = date 2025 Time.May 1
                            , quantity = 1000
                            , updateType = UpdateReceivingSupplies
                            }
                        ]

                    distributions =
                        [ { dateMeasured = date 2025 Time.Jul 10, distributedAmount = 10 }
                        , { dateMeasured = date 2025 Time.Aug 10, distributedAmount = 10 }
                        , { dateMeasured = date 2025 Time.Sep 10, distributedAmount = 10 }
                        , { dateMeasured = date 2025 Time.Oct 10, distributedAmount = 10 }
                        , { dateMeasured = date 2025 Time.Nov 10, distributedAmount = 10 }
                        , { dateMeasured = date 2025 Time.Dec 10, distributedAmount = 10 }
                        ]

                    result =
                        generateStockManagementDataFromDistributions currentDate distributions stockUpdates
                in
                lookupMonth ( 1, 26 ) result
                    |> Maybe.map .consumptionAverage
                    |> Maybe.map (\avg -> Expect.within (Absolute 0.01) 10 avg)
                    |> Maybe.withDefault (Expect.fail "Month not found in result")
        , test "consumption average for the current month uses its 6 preceding months, not the current partial month" <|
            \_ ->
                let
                    stockUpdates =
                        [ makeStockUpdate
                            { dateRecorded = date 2025 Time.May 1
                            , quantity = 1000
                            , updateType = UpdateReceivingSupplies
                            }
                        ]

                    distributions =
                        [ { dateMeasured = date 2025 Time.Aug 10, distributedAmount = 12 }
                        , { dateMeasured = date 2025 Time.Sep 10, distributedAmount = 12 }
                        , { dateMeasured = date 2025 Time.Oct 10, distributedAmount = 12 }
                        , { dateMeasured = date 2025 Time.Nov 10, distributedAmount = 12 }
                        , { dateMeasured = date 2025 Time.Dec 10, distributedAmount = 12 }
                        , { dateMeasured = date 2026 Time.Jan 10, distributedAmount = 12 }

                        -- The current month is excluded from its own average.
                        , { dateMeasured = date 2026 Time.Feb 10, distributedAmount = 999 }
                        ]

                    result =
                        generateStockManagementDataFromDistributions currentDate distributions stockUpdates
                in
                lookupMonth currentMonthYear result
                    |> Maybe.map .consumptionAverage
                    |> Maybe.map (\avg -> Expect.within (Absolute 0.01) 12 avg)
                    |> Maybe.withDefault (Expect.fail "Current month not found in result")
        , test "multiple stock updates across months accumulate correctly" <|
            \_ ->
                let
                    stockUpdates =
                        [ makeStockUpdate
                            { dateRecorded = date 2025 Time.Dec 1
                            , quantity = 50
                            , updateType = UpdateReceivingSupplies
                            }
                        , makeStockUpdate
                            { dateRecorded = date 2026 Time.Jan 15
                            , quantity = 30
                            , updateType = UpdateReceivingSupplies
                            }
                        ]

                    distributions =
                        [ { dateMeasured = date 2025 Time.Dec 10, distributedAmount = 20 }
                        , { dateMeasured = date 2026 Time.Jan 5, distributedAmount = 10 }
                        ]

                    result =
                        generateStockManagementDataFromDistributions currentDate distributions stockUpdates
                in
                Expect.all
                    [ \_ ->
                        lookupMonth ( 12, 25 ) result
                            |> Maybe.andThen .currentBalance
                            |> Expect.equal (Just 30)
                    , \_ ->
                        lookupMonth ( 1, 26 ) result
                            |> Maybe.andThen .currentBalance
                            |> Expect.equal (Just 50)
                    , \_ ->
                        lookupMonth currentMonthYear result
                            |> Maybe.andThen .currentBalance
                            |> Expect.equal (Just 50)
                    ]
                    ()
        ]


{-| The CHW village Stock Management page, seen through
`resolveVillageStockManagementData`. The page calls it repeatedly while it is
shown, and stores each result in `db.villageStockManagementData` under the
health centre; `dispatch` below does exactly that.

Fixture, with the current date 15 Feb 2026:

  - Residents of the village: one mother and one child.
  - Aheza to residents: child 1.5 in Dec 2025; mother 3 and child 4 in Jan 2026;
    mother 2 in Feb 2026.
  - Aheza to people who live elsewhere: a mother 100 in Jan 2026, a child 50 in
    Feb 2026.
  - Stock updates: 100 for the village in Dec 2025 (the first one, so the setup
    month), 10 for the village in Feb 2026, 1000 for another village in Jan 2026,
    and 500 with no village at all in Feb 2026.

So the village page should read:

  - Issued: Dec 1.5, Jan 7, Feb 2.
  - Received: Dec 100, Jan 0, Feb 10.
  - Balance: Dec 98.5, Jan 91.5, Feb 99.5.
  - Consumption average (previous 6 months / 6): Jan 1.5 / 6, Feb 8.5 / 6.

When the residents were not taken into account, every Issued is 0, every
average is 0 and the balances read Dec 100, Jan 100, Feb 110.

-}
villageStockManagementTest : Test
villageStockManagementTest =
    let
        currentDate =
            date 2026 Time.Feb 15

        healthCenterId : HealthCenterId
        healthCenterId =
            toEntityUuid "village-test-health-center"

        villageId : VillageId
        villageId =
            toEntityUuid "village-test-village"

        otherVillageId : VillageId
        otherVillageId =
            toEntityUuid "village-test-other-village"

        residentMotherId : PersonId
        residentMotherId =
            toEntityUuid "village-test-resident-mother"

        residentChildId : PersonId
        residentChildId =
            toEntityUuid "village-test-resident-child"

        outsiderMotherId : PersonId
        outsiderMotherId =
            toEntityUuid "village-test-outsider-mother"

        outsiderChildId : PersonId
        outsiderChildId =
            toEntityUuid "village-test-outsider-child"

        december : MonthYear
        december =
            ( 12, 25 )

        january : MonthYear
        january =
            ( 1, 26 )

        february : MonthYear
        february =
            ( 2, 26 )

        ahezaMother : String -> PersonId -> NominalDate -> Float -> ( AhezaMotherId, AhezaMother )
        ahezaMother id personId dateMeasured amount =
            ( toEntityUuid id
            , { dateMeasured = dateMeasured
              , nurse = Nothing
              , healthCenter = Just healthCenterId
              , participantId = personId
              , deleted = False
              , encounterId = Nothing
              , value = { distributedAmount = amount, distributionReason = Nothing }
              }
            )

        ahezaChild : String -> PersonId -> NominalDate -> Float -> ( AhezaChildId, AhezaChild )
        ahezaChild id personId dateMeasured amount =
            ( toEntityUuid id
            , { dateMeasured = dateMeasured
              , nurse = Nothing
              , healthCenter = Just healthCenterId
              , participantId = personId
              , deleted = False
              , encounterId = Nothing
              , value = amount
              }
            )

        stockUpdateFor : String -> Maybe VillageId -> NominalDate -> Int -> ( StockUpdateId, StockUpdate )
        stockUpdateFor id village dateRecorded quantity =
            let
                stockUpdate =
                    makeStockUpdate
                        { dateRecorded = dateRecorded
                        , quantity = quantity
                        , updateType = UpdateReceivingSupplies
                        }
            in
            ( toEntityUuid id, { stockUpdate | village = village } )

        measurements : VillageStockManagementMeasurements
        measurements =
            { ahezaChild =
                Dict.fromList
                    [ ahezaChild "child-dec" residentChildId (date 2025 Time.Dec 20) 1.5
                    , ahezaChild "child-jan" residentChildId (date 2026 Time.Jan 20) 4
                    , ahezaChild "outsider-child-feb" outsiderChildId (date 2026 Time.Feb 8) 50
                    ]
            , ahezaMother =
                Dict.fromList
                    [ ahezaMother "mother-jan" residentMotherId (date 2026 Time.Jan 10) 3
                    , ahezaMother "outsider-mother-jan" outsiderMotherId (date 2026 Time.Jan 12) 100
                    , ahezaMother "mother-feb" residentMotherId (date 2026 Time.Feb 5) 2
                    ]
            , stockUpdate =
                Dict.fromList
                    [ stockUpdateFor "village-dec" (Just villageId) (date 2025 Time.Dec 1) 100
                    , stockUpdateFor "other-village-jan" (Just otherVillageId) (date 2026 Time.Jan 3) 1000
                    , stockUpdateFor "village-feb" (Just villageId) (date 2026 Time.Feb 1) 10
                    , stockUpdateFor "no-village-feb" Nothing (date 2026 Time.Feb 2) 500
                    ]
            }

        residents : Dict PersonId Person
        residents =
            Dict.fromList
                [ ( residentMotherId, testPerson )
                , ( residentChildId, testChild (date 2024 Time.Jan 1) )
                ]

        withMeasurements : WebData VillageStockManagementMeasurements -> ModelIndexedDb -> ModelIndexedDb
        withMeasurements shape db =
            { db | villageStockManagementMeasurements = Dict.insert healthCenterId shape db.villageStockManagementMeasurements }

        withResidentsOf : VillageId -> WebData (Dict PersonId Person) -> ModelIndexedDb -> ModelIndexedDb
        withResidentsOf village shape db =
            { db | peopleInVillage = Dict.insert village shape db.peopleInVillage }

        withResidents : WebData (Dict PersonId Person) -> ModelIndexedDb -> ModelIndexedDb
        withResidents =
            withResidentsOf villageId

        withStoredData : WebData StockManagementData -> ModelIndexedDb -> ModelIndexedDb
        withStoredData shape db =
            { db | villageStockManagementData = Dict.insert healthCenterId shape db.villageStockManagementData }

        -- One round of the page: calculate, then store the result under the
        -- health centre, as the page does each time.
        dispatch : ModelIndexedDb -> ModelIndexedDb
        dispatch db =
            withStoredData (resolveVillageStockManagementData currentDate healthCenterId villageId db) db

        -- What the page has to show: the stored value; no entry means nothing
        -- calculated yet.
        shown : ModelIndexedDb -> WebData StockManagementData
        shown db =
            Dict.get healthCenterId db.villageStockManagementData
                |> Maybe.withDefault NotAsked

        -- The residents are already loaded when the page first calculates.
        everythingLoaded : ModelIndexedDb
        everythingLoaded =
            emptyModelIndexedDb
                |> withMeasurements (Success measurements)
                |> withResidents (Success residents)
                |> dispatch

        -- The page opens with the measurements loaded but before the
        -- residents: nothing requested yet for a couple of rounds, then the
        -- request in flight, then the residents arrive and the page calculates
        -- again.
        residentsLoadLater : ModelIndexedDb
        residentsLoadLater =
            emptyModelIndexedDb
                |> withMeasurements (Success measurements)
                |> dispatch
                |> dispatch
                |> withResidents Loading
                |> dispatch
                |> withResidents (Success residents)
                |> dispatch

        -- The residents load first; the measurements arrive later.
        measurementsLoadLater : ModelIndexedDb
        measurementsLoadLater =
            emptyModelIndexedDb
                |> withResidents (Success residents)
                |> dispatch
                |> withMeasurements Loading
                |> dispatch
                |> withMeasurements (Success measurements)
                |> dispatch

        forMonth : MonthYear -> (DataForMonth -> a) -> WebData StockManagementData -> Maybe a
        forMonth monthYear field data =
            RemoteData.toMaybe data
                |> Maybe.andThen (Dict.get monthYear)
                |> Maybe.map field

        balanceFor : MonthYear -> WebData StockManagementData -> Maybe Float
        balanceFor monthYear data =
            forMonth monthYear .currentBalance data
                |> Maybe.andThen identity

        startingStockFor : MonthYear -> WebData StockManagementData -> Maybe Float
        startingStockFor monthYear data =
            forMonth monthYear .startingStock data
                |> Maybe.andThen identity

        expectFigure : String -> Float -> Maybe Float -> Expectation
        expectFigure label expected actual =
            case actual of
                Just value ->
                    Expect.within (Absolute 0.001) expected value
                        |> Expect.onFail (label ++ ": expected " ++ String.fromFloat expected ++ ", got " ++ String.fromFloat value)

                Nothing ->
                    Expect.fail (label ++ ": expected " ++ String.fromFloat expected ++ ", but no figure is shown")

        expectIssued : WebData StockManagementData -> Expectation
        expectIssued =
            Expect.all
                [ forMonth december .issued >> expectFigure "Issued Dec 2025" 1.5
                , forMonth january .issued >> expectFigure "Issued Jan 2026" 7
                , forMonth february .issued >> expectFigure "Issued Feb 2026" 2
                ]

        -- The literal failure of the issue: figures are shown, and a month in
        -- which residents received Aheza reads Issued 0.
        showsZeroIssuedForAhezaMonth : WebData StockManagementData -> Bool
        showsZeroIssuedForAhezaMonth data =
            List.any
                (\monthYear -> forMonth monthYear .issued data == Just 0)
                [ december, january, february ]

        -- Runs one criterion against both page flows, so each flow gets its
        -- own line in the results.
        inBothFlows : String -> (WebData StockManagementData -> Expectation) -> List Test
        inBothFlows name expectation =
            [ test (name ++ " (residents already loaded when the page opens)") <|
                \_ -> expectation (shown everythingLoaded)
            , test (name ++ " (page opened before the residents loaded)") <|
                \_ -> expectation (shown residentsLoadLater)
            ]
    in
    describe "resolveVillageStockManagementData"
        (List.concat
            [ inBothFlows "each month's Issued figure is the total of the Aheza (mother and child) distributions to residents of the village in that month"
                expectIssued
            , [ test "opening the page before the village's residents have loaded never shows Issued as 0 for a month in which residents received Aheza" <|
                    \_ ->
                        let
                            -- Every way the residents can be "not loaded yet",
                            -- crossed with both ways the stored data can mean
                            -- "not calculated yet". Each is dispatched twice,
                            -- since the page calls repeatedly.
                            residentsNotLoaded =
                                [ ( "no residents entry", identity )
                                , ( "residents NotAsked", withResidents NotAsked )
                                , ( "residents Loading", withResidents Loading )
                                , ( "only another village's residents loaded", withResidentsOf otherVillageId (Success residents) )
                                ]

                            storedNotCalculated =
                                [ ( "no stored data", identity )
                                , ( "stored data NotAsked", withStoredData NotAsked )
                                ]

                            failing =
                                residentsNotLoaded
                                    |> List.concatMap
                                        (\( residentsLabel, setResidents ) ->
                                            List.filterMap
                                                (\( storedLabel, setStored ) ->
                                                    let
                                                        result =
                                                            emptyModelIndexedDb
                                                                |> withMeasurements (Success measurements)
                                                                |> setResidents
                                                                |> setStored
                                                                |> dispatch
                                                                |> dispatch
                                                                |> shown
                                                    in
                                                    if showsZeroIssuedForAhezaMonth result then
                                                        Just (residentsLabel ++ ", " ++ storedLabel)

                                                    else
                                                        Nothing
                                                )
                                                storedNotCalculated
                                        )
                        in
                        Expect.equal [] failing
              , test "the figures appear once both the measurements and the residents have loaded (residents load last)" <|
                    \_ -> expectIssued (shown residentsLoadLater)
              , test "the figures appear once both the measurements and the residents have loaded (measurements load last)" <|
                    \_ -> expectIssued (shown measurementsLoadLater)
              , test "no figures are shown while the measurements have not loaded, even with the residents loaded" <|
                    \_ ->
                        emptyModelIndexedDb
                            |> withResidents (Success residents)
                            |> withMeasurements Loading
                            |> dispatch
                            |> shown
                            |> RemoteData.isSuccess
                            |> Expect.equal False
              , test "a village whose residents have loaded and number none shows its figures, with Issued 0" <|
                    \_ ->
                        emptyModelIndexedDb
                            |> withMeasurements (Success measurements)
                            |> withResidents (Success Dict.empty)
                            |> dispatch
                            |> shown
                            |> Expect.all
                                [ forMonth december .issued >> expectFigure "Issued Dec 2025" 0
                                , forMonth january .issued >> expectFigure "Issued Jan 2026" 0
                                , forMonth february .issued >> expectFigure "Issued Feb 2026" 0
                                , forMonth february .received >> expectFigure "Received Feb 2026" 10
                                ]
              , test "once the figures are shown, further rounds of the page keep them" <|
                    \_ ->
                        residentsLoadLater
                            |> dispatch
                            |> dispatch
                            |> shown
                            |> expectIssued
              ]
            , inBothFlows "the consumption average and the monthly balances agree with those Issued figures"
                (Expect.all
                    [ forMonth january .consumptionAverage >> expectFigure "Average Jan 2026" (1.5 / 6)
                    , forMonth february .consumptionAverage >> expectFigure "Average Feb 2026" (8.5 / 6)
                    , balanceFor december >> expectFigure "Balance Dec 2025" 98.5
                    , startingStockFor january >> expectFigure "Starting stock Jan 2026" 98.5
                    , balanceFor january >> expectFigure "Balance Jan 2026" 91.5
                    , startingStockFor february >> expectFigure "Starting stock Feb 2026" 91.5
                    , balanceFor february >> expectFigure "Balance Feb 2026" 99.5
                    ]
                )
            , inBothFlows "Aheza distributed to people who do not live in the village is not counted"
                (Expect.all
                    [ forMonth january .issued >> expectFigure "Issued Jan 2026 (outsider mother's 100 excluded)" 7
                    , forMonth february .issued >> expectFigure "Issued Feb 2026 (outsider child's 50 excluded)" 2
                    ]
                )
            , inBothFlows "stock updates recorded for other villages are not counted"
                (forMonth january .received >> expectFigure "Received Jan 2026 (other village's 1000 excluded)" 0)
            , inBothFlows "stock updates recorded with no village are not counted"
                (forMonth february .received >> expectFigure "Received Feb 2026 (no-village 500 excluded)" 10)
            ]
        )


all : Test
all =
    describe "StockUpdate tests"
        [ generateDataTest
        , villageStockManagementTest
        ]
