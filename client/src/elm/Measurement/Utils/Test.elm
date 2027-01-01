module Measurement.Utils.Test exposing (all)

import AssocList as Dict
import Backend.ChildScoreboardEncounter.Model exposing (emptyChildScoreboardEncounter)
import Backend.Entities exposing (PersonId)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..))
import Backend.Measurement.Model
    exposing
        ( AdministrationNote(..)
        , ChildScoreboardMeasurements
        , VaccinationValue
        , VaccineDose(..)
        , WellChildVaccineType(..)
        )
import Backend.Measurement.Utils exposing (getMeasurementValueFunc)
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Backend.WellChildEncounter.Model exposing (WellChildEncounterType(..), emptyWellChildEncounter)
import Date exposing (Unit(..))
import EverySet
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate)
import Html exposing (Html, div)
import Measurement.Model exposing (VaccinationForm, VaccinationProgressDict, emptyVaccinationForm)
import Measurement.Utils
    exposing
        ( getAllDosesForVaccine
        , initialOpvAdministeredOnVaccinationForm
        , toVaccinationValueWithDefault
        , vaccinationFormWithDefault
        )
import Pages.ChildScoreboard.Activity.Model
import Pages.ChildScoreboard.Activity.Update
import Pages.ChildScoreboard.Activity.View
import Pages.ChildScoreboard.Encounter.Utils
import Pages.WellChild.Activity.Model
import Pages.WellChild.Activity.Update
import Pages.WellChild.Activity.Utils
import Pages.WellChild.Encounter.Utils
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, text)
import TestFixtures
    exposing
        ( emptyWellChildMeasurements
        , expectDoseInHistory
        , expectSaveEnabled
        , expectYesAnswerSends
        , testChild
        , testParticipant
        , vaccinationQuestionPrevious
        , vaccinationQuestionToday
        , wrapMeasurement
        )
import Time
import Translate.Model exposing (Language(..))


all : Test
all =
    describe "Measurement.Utils"
        [ initialOpvAdministeredOnVaccinationFormTests
        , opvDosesOnImmunisationFormTests
        ]


{-| How many OPV doses the child is expected to have, as the immunisation form
works it out: four with a birth dose, three without one.

Every child here is born on 1 July 2026. `history` holds the doses of earlier
visits, `progress` holds those and the doses already saved at this visit.

-}
initialOpvAdministeredOnVaccinationFormTests : Test
initialOpvAdministeredOnVaccinationFormTests =
    let
        birthDate =
            Date.fromCalendarDate 2026 Time.Jul 1

        daysOld days =
            Date.add Days days birthDate

        opv : List ( VaccineDose, Int ) -> VaccinationProgressDict
        opv doses =
            doses
                |> List.map (Tuple.mapSecond daysOld)
                |> Dict.fromList
                |> Dict.singleton VaccineOPV

        noOpv =
            Dict.singleton VaccineOPV Dict.empty

        birthDose =
            opv [ ( VaccineDoseFirst, 2 ) ]

        untouched : VaccinationForm ()
        untouched =
            emptyVaccinationForm

        -- A form on which doses were entered or deleted at this visit, and
        -- the doses it is left with.
        edited doses =
            { untouched
                | administeredDoses = List.map Tuple.first doses |> EverySet.fromList |> Just
                , administrationDates = List.map (Tuple.second >> daysOld) doses |> EverySet.fromList |> Just
                , administeredDosesDirty = True
            }

        -- A form opened on what was saved at this visit, with no change made.
        reopened doses =
            let
                form =
                    edited doses
            in
            { form | administeredDosesDirty = False }

        expectDoses count history progress form =
            getAllDosesForVaccine SiteRwanda
                (initialOpvAdministeredOnVaccinationForm birthDate history progress form)
                VaccineOPV
                |> List.length
                |> Expect.equal count
    in
    describe "initialOpvAdministeredOnVaccinationForm"
        [ describe "A child whose OPV birth dose is on record from an earlier visit is expected to have four OPV doses, before and after a dose is entered on the form"
            [ test "before a dose is entered" <|
                \_ -> expectDoses 4 birthDose birthDose untouched
            , test "after dose 2 is entered" <|
                \_ -> expectDoses 4 birthDose birthDose (edited [ ( VaccineDoseSecond, 42 ) ])
            , test "after doses 2 and 3 are entered" <|
                \_ -> expectDoses 4 birthDose birthDose (edited [ ( VaccineDoseSecond, 42 ), ( VaccineDoseThird, 70 ) ])
            , test "after dose 2 is entered and deleted" <|
                \_ -> expectDoses 4 birthDose birthDose (edited [])
            , test "after a dose is marked as not received today, with no dose ever entered" <|
                \_ -> expectDoses 4 birthDose birthDose { untouched | administeredDosesDirty = True }
            , test "with doses 2 and 3 saved at this visit, before another change" <|
                \_ ->
                    expectDoses 4
                        birthDose
                        (opv [ ( VaccineDoseFirst, 2 ), ( VaccineDoseSecond, 42 ), ( VaccineDoseThird, 70 ) ])
                        (reopened [ ( VaccineDoseSecond, 42 ), ( VaccineDoseThird, 70 ) ])
            , test "with doses 2 and 3 saved at this visit, after dose 3 is deleted" <|
                \_ ->
                    expectDoses 4
                        birthDose
                        (opv [ ( VaccineDoseFirst, 2 ), ( VaccineDoseSecond, 42 ), ( VaccineDoseThird, 70 ) ])
                        (edited [ ( VaccineDoseSecond, 42 ) ])
            , test "when the birth dose was given on the day of birth" <|
                \_ ->
                    let
                        history =
                            opv [ ( VaccineDoseFirst, 0 ) ]
                    in
                    expectDoses 4 history history (edited [ ( VaccineDoseSecond, 42 ) ])
            , test "when the birth dose was given 13 days after birth" <|
                \_ ->
                    let
                        history =
                            opv [ ( VaccineDoseFirst, 13 ) ]
                    in
                    expectDoses 4 history history (edited [ ( VaccineDoseSecond, 42 ) ])
            ]
        , describe "A child with no OPV dose within 14 days of birth is still expected to have three doses"
            [ test "no OPV dose at all, before a dose is entered" <|
                \_ -> expectDoses 3 Dict.empty Dict.empty untouched
            , test "earlier visits hold no OPV dose, after late doses are entered" <|
                \_ -> expectDoses 3 noOpv noOpv (edited [ ( VaccineDoseFirst, 42 ), ( VaccineDoseSecond, 70 ) ])
            , test "first dose given 15 days after birth, before a dose is entered" <|
                \_ ->
                    let
                        history =
                            opv [ ( VaccineDoseFirst, 15 ) ]
                    in
                    expectDoses 3 history history untouched
            , test "first dose given 15 days after birth, after dose 2 is entered" <|
                \_ ->
                    let
                        history =
                            opv [ ( VaccineDoseFirst, 15 ) ]
                    in
                    expectDoses 3 history history (edited [ ( VaccineDoseSecond, 70 ) ])
            , test "a birth dose of another vaccine (BCG) is not an OPV birth dose" <|
                \_ ->
                    let
                        history =
                            Dict.singleton VaccineBCG (Dict.singleton VaccineDoseFirst (daysOld 0))
                    in
                    expectDoses 3 history history (edited [ ( VaccineDoseFirst, 42 ) ])
            ]
        , describe "If the only birth dose was entered at this visit and is then deleted on the form, three doses are expected again"
            [ test "four doses while it is on the form" <|
                \_ -> expectDoses 4 noOpv noOpv (edited [ ( VaccineDoseFirst, 2 ) ])
            , test "four doses while it is saved at this visit" <|
                \_ -> expectDoses 4 noOpv birthDose (reopened [ ( VaccineDoseFirst, 2 ) ])
            , test "three once deleted, never having been saved" <|
                \_ -> expectDoses 3 noOpv noOpv (edited [])
            , test "three once deleted, having been saved at this visit" <|
                \_ -> expectDoses 3 noOpv birthDose (edited [])
            , test "three once replaced by a late first dose, having been saved at this visit" <|
                \_ -> expectDoses 3 noOpv birthDose (edited [ ( VaccineDoseFirst, 42 ) ])
            ]
        ]


{-| The programme of a visit. A Well Child visit is a nurse's or a CHW's.
-}
type Programme
    = ChildScoreboard
    | WellChild WellChildEncounterType


{-| What the user does on the OPV form.
-}
type Tap
    = Deletes VaccineDose NominalDate
      -- "Administered previously?" Yes, picks the date, saves it.
    | EntersAsGivenPreviously VaccineDose NominalDate
    | SaysNotGivenPreviously VaccineDose
    | SaysReceivesToday VaccineDose Bool


{-| A programme's OPV form, reached the way the page reaches it: taps go
through the page's `update`, the saved doses come from the database, and the
form is built from the page's own assembled data.
-}
type alias Page msg =
    { name : String
    , programme : Programme
    , formAfter : ModelIndexedDb -> List Tap -> VaccinationForm msg
    , view : ModelIndexedDb -> VaccinationForm msg -> ( List (Html msg), Int, Int )
    , yesGivenPreviously : VaccineDose -> msg
    , yesReceivesToday : VaccineDose -> msg
    }


{-| The child at today's visit: earlier OPV records, each with the programme
and the day of its visit, and the OPV record already saved at today's visit.
-}
type alias Child =
    { birthDate : NominalDate
    , earlierVisits : List ( Programme, NominalDate, VaccinationValue )
    , savedToday : Maybe VaccinationValue
    }


{-| The day of the visit at which the form is used.
-}
today : NominalDate
today =
    Date.fromCalendarDate 2026 Time.Nov 10


currentVisit : String
currentVisit =
    "visit-today"


wellChildPage : String -> Site -> WellChildEncounterType -> Page Pages.WellChild.Activity.Model.Msg
wellChildPage name site encounterType =
    let
        toMsgs tap =
            case tap of
                Deletes dose date ->
                    [ Pages.WellChild.Activity.Model.DeleteVaccinationUpdateDate VaccineOPV dose date ]

                EntersAsGivenPreviously dose date ->
                    [ Pages.WellChild.Activity.Model.SetUpdatePreviousVaccines VaccineOPV dose True
                    , Pages.WellChild.Activity.Model.SetVaccinationUpdateDate VaccineOPV date
                    , Pages.WellChild.Activity.Model.SaveVaccinationUpdateDate VaccineOPV dose
                    ]

                SaysNotGivenPreviously dose ->
                    [ Pages.WellChild.Activity.Model.SetUpdatePreviousVaccines VaccineOPV dose False ]

                SaysReceivesToday dose value ->
                    [ Pages.WellChild.Activity.Model.SetWillReceiveVaccineToday VaccineOPV dose value ]

        assembled db =
            Pages.WellChild.Encounter.Utils.generateAssembledData site (toEntityUuid currentVisit) db
                |> RemoteData.toMaybe
    in
    { name = name
    , programme = WellChild encounterType
    , formAfter =
        \db taps ->
            let
                form =
                    List.concatMap toMsgs taps
                        |> List.foldl
                            (\msg model ->
                                let
                                    ( updated, _, _ ) =
                                        Pages.WellChild.Activity.Update.update today site (toEntityUuid currentVisit) db msg model
                                in
                                updated
                            )
                            Pages.WellChild.Activity.Model.emptyModel
                        |> .immunisationData
                        |> .opvForm
            in
            assembled db
                |> Maybe.andThen (.measurements >> .opvImmunisation >> getMeasurementValueFunc)
                |> vaccinationFormWithDefault form
    , view =
        \db form ->
            assembled db
                |> Maybe.map
                    (\data ->
                        Pages.WellChild.Activity.Utils.vaccinationFormDynamicContentAndTasks English today site data VaccineOPV form
                    )
                |> Maybe.withDefault ( [], 0, 1 )
    , yesGivenPreviously = \dose -> Pages.WellChild.Activity.Model.SetUpdatePreviousVaccines VaccineOPV dose True
    , yesReceivesToday = \dose -> Pages.WellChild.Activity.Model.SetWillReceiveVaccineToday VaccineOPV dose True
    }


childScoreboardPage : String -> Site -> Page Pages.ChildScoreboard.Activity.Model.Msg
childScoreboardPage name site =
    let
        toMsgs tap =
            case tap of
                Deletes dose date ->
                    [ Pages.ChildScoreboard.Activity.Model.DeleteVaccinationUpdateDate VaccineOPV dose date ]

                EntersAsGivenPreviously dose date ->
                    [ Pages.ChildScoreboard.Activity.Model.SetUpdatePreviousVaccines VaccineOPV dose True
                    , Pages.ChildScoreboard.Activity.Model.SetVaccinationUpdateDate VaccineOPV date
                    , Pages.ChildScoreboard.Activity.Model.SaveVaccinationUpdateDate VaccineOPV dose
                    ]

                SaysNotGivenPreviously dose ->
                    [ Pages.ChildScoreboard.Activity.Model.SetUpdatePreviousVaccines VaccineOPV dose False ]

                SaysReceivesToday dose value ->
                    [ Pages.ChildScoreboard.Activity.Model.SetWillReceiveVaccineToday VaccineOPV dose value ]

        assembled db =
            Pages.ChildScoreboard.Encounter.Utils.generateAssembledData site (toEntityUuid currentVisit) db
                |> RemoteData.toMaybe
    in
    { name = name
    , programme = ChildScoreboard
    , formAfter =
        \db taps ->
            let
                form =
                    List.concatMap toMsgs taps
                        |> List.foldl
                            (\msg model ->
                                let
                                    ( updated, _, _ ) =
                                        Pages.ChildScoreboard.Activity.Update.update today site (toEntityUuid currentVisit) db msg model
                                in
                                updated
                            )
                            Pages.ChildScoreboard.Activity.Model.emptyModel
                        |> .immunisationData
                        |> .opvForm
            in
            assembled db
                |> Maybe.andThen (.measurements >> .opvImmunisation >> getMeasurementValueFunc)
                |> vaccinationFormWithDefault form
    , view =
        \db form ->
            assembled db
                |> Maybe.map
                    (\data ->
                        Pages.ChildScoreboard.Activity.View.vaccinationFormDynamicContentAndTasks English today site data VaccineOPV form
                    )
                |> Maybe.withDefault ( [], 0, 1 )
    , yesGivenPreviously = \dose -> Pages.ChildScoreboard.Activity.Model.SetUpdatePreviousVaccines VaccineOPV dose True
    , yesReceivesToday = \dose -> Pages.ChildScoreboard.Activity.Model.SetWillReceiveVaccineToday VaccineOPV dose True
    }


{-| The device's database for the child, with today's visit in the page's
programme. The child has one participant in each programme.
-}
dbFor : Programme -> Child -> ModelIndexedDb
dbFor currentProgramme child =
    let
        childId : PersonId
        childId =
            toEntityUuid "child"

        scoreboardParticipantId =
            toEntityUuid "scoreboard-participant"

        wellChildParticipantId =
            toEntityUuid "well-child-participant"

        participant encounterType =
            let
                emptyParticipant =
                    testParticipant child.birthDate encounterType
            in
            { emptyParticipant | person = childId }

        participants =
            [ ( scoreboardParticipantId, participant ChildScoreboardEncounter )
            , ( wellChildParticipantId, participant WellChildEncounter )
            ]

        visits =
            { visitId = currentVisit, programme = currentProgramme, date = today, saved = child.savedToday }
                :: List.indexedMap
                    (\index ( programme, date, value ) ->
                        { visitId = "earlier-visit-" ++ String.fromInt index
                        , programme = programme
                        , date = date
                        , saved = Just value
                        }
                    )
                    child.earlierVisits

        scoreboardVisits =
            List.filter (.programme >> (==) ChildScoreboard) visits

        scoreboardEncounters =
            List.map
                (\visit ->
                    ( toEntityUuid visit.visitId
                    , emptyChildScoreboardEncounter scoreboardParticipantId visit.date Nothing
                    )
                )
                scoreboardVisits

        wellChildVisits =
            List.filterMap
                (\visit ->
                    case visit.programme of
                        ChildScoreboard ->
                            Nothing

                        WellChild encounterType ->
                            Just ( encounterType, visit )
                )
                visits

        wellChildEncounters =
            List.map
                (\( encounterType, visit ) ->
                    ( toEntityUuid visit.visitId
                    , emptyWellChildEncounter wellChildParticipantId visit.date encounterType Nothing
                    )
                )
                wellChildVisits

        successes =
            List.map (Tuple.mapSecond Success) >> Dict.fromList
    in
    { emptyModelIndexedDb
        | people = Dict.singleton childId (Success (testChild child.birthDate))
        , individualParticipants = successes participants
        , individualParticipantsByPerson = Dict.singleton childId (Success (Dict.fromList participants))
        , childScoreboardEncounters = successes scoreboardEncounters
        , childScoreboardEncountersByParticipant =
            Dict.singleton scoreboardParticipantId (Success (Dict.fromList scoreboardEncounters))
        , childScoreboardMeasurements =
            scoreboardVisits
                |> List.map
                    (\visit ->
                        ( toEntityUuid visit.visitId
                        , { emptyChildScoreboardMeasurements
                            | opvImmunisation = Maybe.andThen (wrapMeasurement visit.date) visit.saved
                          }
                        )
                    )
                |> successes
        , wellChildEncounters = successes wellChildEncounters
        , wellChildEncountersByParticipant =
            Dict.singleton wellChildParticipantId (Success (Dict.fromList wellChildEncounters))
        , wellChildMeasurements =
            wellChildVisits
                |> List.map
                    (\( _, visit ) ->
                        ( toEntityUuid visit.visitId
                        , { emptyWellChildMeasurements
                            | opvImmunisation = Maybe.andThen (wrapMeasurement visit.date) visit.saved
                          }
                        )
                    )
                |> successes
    }


emptyChildScoreboardMeasurements : ChildScoreboardMeasurements
emptyChildScoreboardMeasurements =
    { ncda = Nothing
    , bcgImmunisation = Nothing
    , dtpImmunisation = Nothing
    , dtpStandaloneImmunisation = Nothing
    , ipvImmunisation = Nothing
    , mrImmunisation = Nothing
    , opvImmunisation = Nothing
    , pcv13Immunisation = Nothing
    , rotarixImmunisation = Nothing
    }


{-| The OPV form of a child, at a visit on 10 November 2026.

With a birth dose, doses 2, 3 and 4 are due from 6, 10 and 14 weeks of age, and
at least four weeks after the dose before. Without one, doses 1, 2 and 3 are
due four weeks apart and there is no dose 4.

A Well Child nurse can also record a dose as given today. A CHW, on Well Child
and on the Child Scoreboard, only records doses given previously.

-}
opvDosesOnImmunisationFormTests : Test
opvDosesOnImmunisationFormTests =
    describe "OPV doses asked about on the immunisation form"
        [ opvDosesTestsFor (wellChildPage "Well Child nurse" SiteRwanda PediatricCare)
        , opvDosesTestsFor (wellChildPage "Well Child CHW" SiteRwanda PediatricCareChw)
        , opvDosesTestsFor (childScoreboardPage "Child Scoreboard" SiteRwanda)
        , opvDosesTestsFor (wellChildPage "Well Child nurse, Burundi" SiteBurundi PediatricCare)
        , opvDosesTestsFor (wellChildPage "Well Child CHW, Burundi" SiteBurundi PediatricCareChw)
        , opvDosesTestsFor (childScoreboardPage "Child Scoreboard, Burundi" SiteBurundi)
        ]


opvDosesTestsFor : Page msg -> Test
opvDosesTestsFor page =
    let
        isNurse =
            page.programme == WellChild PediatricCare

        nurseOnly tests =
            if isNurse then
                tests

            else
                []

        chwOnly tests =
            if isNurse then
                []

            else
                tests

        bornWeeksAgo weeks =
            { birthDate = Date.add Weeks -weeks today
            , earlierVisits = []
            , savedToday = Nothing
            }

        atAge unit count child =
            Date.add unit count child.birthDate

        -- One dose, recorded on the day it was given at a visit of that day.
        withEarlierDose programme dose date child =
            { child
                | earlierVisits =
                    ( programme
                    , date
                    , VaccinationValue (EverySet.singleton dose) (EverySet.singleton date) AdministeredToday
                    )
                        :: child.earlierVisits
            }

        withBirthDoseFrom programme child =
            withEarlierDose programme VaccineDoseFirst (atAge Days 2 child) child

        withBirthDose =
            withBirthDoseFrom page.programme

        withSavedToday doses child =
            { child
                | savedToday =
                    Just
                        (VaccinationValue
                            (List.map Tuple.first doses |> EverySet.fromList)
                            (List.map Tuple.second doses |> EverySet.fromList)
                            AdministeredPreviously
                        )
            }

        enters unit doses child =
            List.map (\( dose, age ) -> EntersAsGivenPreviously dose (atAge unit age child)) doses

        entersDoses2And3 =
            enters Weeks [ ( VaccineDoseSecond, 6 ), ( VaccineDoseThird, 10 ) ]

        formAfter child taps =
            page.formAfter (dbFor page.programme child) taps

        viewAfter child taps =
            page.view (dbFor page.programme child) (formAfter child taps)

        savedAfter child taps =
            toVaccinationValueWithDefault child.savedToday (formAfter child taps)

        inputsOf ( inputs, _, _ ) =
            inputs

        asQuery =
            inputsOf >> div [] >> Query.fromHtml

        asksAboutDose dose view =
            view
                |> Expect.all
                    [ asQuery >> Query.has [ text vaccinationQuestionPrevious ]
                    , inputsOf >> expectYesAnswerSends 0 (page.yesGivenPreviously dose)
                    ]

        -- The question is there and has no answer yet, so Save is disabled.
        asksAboutDoseAndWaits dose view =
            view
                |> Expect.all
                    [ asksAboutDose dose
                    , \( _, completed, active ) -> Expect.greaterThan completed active
                    ]

        asksNothingMore view =
            view
                |> Expect.all
                    [ asQuery >> Query.hasNot [ text vaccinationQuestionPrevious ]
                    , asQuery >> Query.hasNot [ text vaccinationQuestionToday ]
                    , expectSaveEnabled
                    ]

        -- The dose history holds exactly these doses.
        showsDoses : List ( Int, NominalDate ) -> ( List (Html msg), Int, Int ) -> Expectation
        showsDoses doses view =
            view
                |> Expect.all
                    ((asQuery >> Query.findAll [ class "history-entry" ] >> Query.count (Expect.equal (List.length doses)))
                        :: List.map (\( dose, date ) -> inputsOf >> expectDoseInHistory dose date) doses
                    )
    in
    describe page.name
        [ describe "A child whose OPV birth dose is on record from an earlier visit, before a dose is entered"
            [ test "aged 17 weeks: the form asks about dose 2" <|
                \_ ->
                    viewAfter (bornWeeksAgo 17 |> withBirthDose) []
                        |> asksAboutDoseAndWaits VaccineDoseSecond
            ]
        , [ ( "Well Child", WellChild PediatricCare ), ( "Child Scoreboard", ChildScoreboard ) ]
            |> List.concatMap
                (\( holderName, holder ) ->
                    [ test ("the " ++ holderName ++ " holds the birth dose, aged 17 weeks: after doses 2 and 3 are entered as given previously, the form asks about dose 4") <|
                        \_ ->
                            let
                                child =
                                    bornWeeksAgo 17 |> withBirthDoseFrom holder
                            in
                            viewAfter child (entersDoses2And3 child)
                                |> Expect.all
                                    [ showsDoses
                                        [ ( 1, atAge Days 2 child )
                                        , ( 2, atAge Weeks 6 child )
                                        , ( 3, atAge Weeks 10 child )
                                        ]
                                    , asksAboutDoseAndWaits VaccineDoseFourth
                                    ]
                    , test ("the " ++ holderName ++ " holds the birth dose, aged 12 weeks: after dose 2 is entered as given at least four weeks ago, the form asks about dose 3") <|
                        \_ ->
                            let
                                child =
                                    bornWeeksAgo 12 |> withBirthDoseFrom holder
                            in
                            viewAfter child (enters Weeks [ ( VaccineDoseSecond, 6 ) ] child)
                                |> Expect.all
                                    [ showsDoses [ ( 1, atAge Days 2 child ), ( 2, atAge Weeks 6 child ) ]
                                    , asksAboutDoseAndWaits VaccineDoseThird
                                    ]
                    ]
                )
            |> describe "This works whichever of Well Child and Child Scoreboard holds the birth dose"
        , describe "For such a child, aged 17 weeks: after doses 2 and 3 are entered as given previously, the form asks about dose 4"
            [ test "with doses 2 and 3 saved, when the form is opened again" <|
                \_ ->
                    let
                        child =
                            bornWeeksAgo 17 |> withBirthDose
                    in
                    viewAfter { child | savedToday = savedAfter child (entersDoses2And3 child) } []
                        |> asksAboutDose VaccineDoseFourth
            , test "with dose 2 saved, when the form is opened again and dose 3 is entered" <|
                \_ ->
                    let
                        child =
                            bornWeeksAgo 17 |> withBirthDose
                    in
                    viewAfter
                        (withSavedToday [ ( VaccineDoseSecond, atAge Weeks 6 child ) ] child)
                        (enters Weeks [ ( VaccineDoseThird, 10 ) ] child)
                        |> asksAboutDose VaccineDoseFourth
            , test "with a birth dose given 13 days after birth" <|
                \_ ->
                    let
                        born =
                            bornWeeksAgo 17

                        child =
                            withEarlierDose page.programme VaccineDoseFirst (atAge Days 13 born) born
                    in
                    viewAfter child (entersDoses2And3 child)
                        |> asksAboutDoseAndWaits VaccineDoseFourth
            , test "once dose 4 is entered too, nothing more is asked and Save is enabled" <|
                \_ ->
                    let
                        child =
                            bornWeeksAgo 17 |> withBirthDose
                    in
                    viewAfter child
                        (enters Weeks [ ( VaccineDoseSecond, 6 ), ( VaccineDoseThird, 10 ), ( VaccineDoseFourth, 14 ) ] child)
                        |> Expect.all
                            [ showsDoses
                                [ ( 1, atAge Days 2 child )
                                , ( 2, atAge Weeks 6 child )
                                , ( 3, atAge Weeks 10 child )
                                , ( 4, atAge Weeks 14 child )
                                ]
                            , asksNothingMore
                            ]
            , test "dose 3 given one day less than four weeks ago: dose 4 is not due, nothing is asked and Save is enabled" <|
                \_ ->
                    let
                        child =
                            bornWeeksAgo 17 |> withBirthDose
                    in
                    viewAfter child
                        [ EntersAsGivenPreviously VaccineDoseSecond (atAge Weeks 6 child)
                        , EntersAsGivenPreviously VaccineDoseThird (Date.add Days -27 today)
                        ]
                        |> asksNothingMore
            , test "deleting dose 3 again: the form asks about dose 3" <|
                \_ ->
                    let
                        child =
                            bornWeeksAgo 17 |> withBirthDose
                    in
                    viewAfter child
                        (entersDoses2And3 child ++ [ Deletes VaccineDoseThird (atAge Weeks 10 child) ])
                        |> Expect.all
                            [ showsDoses [ ( 1, atAge Days 2 child ), ( 2, atAge Weeks 6 child ) ]
                            , asksAboutDoseAndWaits VaccineDoseThird
                            ]
            ]
        , describe "Dose 4 at today's visit"
            (nurseOnly
                [ test "For a nurse, dose 4 can then be recorded as given today, when exactly four weeks have passed since dose 3" <|
                    \_ ->
                        let
                            child =
                                bornWeeksAgo 17 |> withBirthDose

                            thirdDoseDate =
                                Date.add Weeks -4 today

                            asked =
                                [ EntersAsGivenPreviously VaccineDoseSecond (atAge Weeks 6 child)
                                , EntersAsGivenPreviously VaccineDoseThird thirdDoseDate
                                , SaysNotGivenPreviously VaccineDoseFourth
                                ]

                            given =
                                asked ++ [ SaysReceivesToday VaccineDoseFourth True ]
                        in
                        Expect.all
                            [ \_ ->
                                viewAfter child asked
                                    |> Expect.all
                                        [ asQuery >> Query.has [ text vaccinationQuestionToday ]
                                        , inputsOf >> expectYesAnswerSends 1 (page.yesReceivesToday VaccineDoseFourth)
                                        ]
                            , \_ ->
                                viewAfter child given
                                    |> Expect.all
                                        [ showsDoses
                                            [ ( 1, atAge Days 2 child )
                                            , ( 2, atAge Weeks 6 child )
                                            , ( 3, thirdDoseDate )
                                            , ( 4, today )
                                            ]
                                        , expectSaveEnabled
                                        ]
                            , \_ ->
                                savedAfter child given
                                    |> Maybe.map
                                        (\value ->
                                            ( List.all (\dose -> EverySet.member dose value.administeredDoses)
                                                [ VaccineDoseSecond, VaccineDoseThird, VaccineDoseFourth ]
                                            , EverySet.member today value.administrationDates
                                            , value.administrationNote
                                            )
                                        )
                                    |> Expect.equal (Just ( True, True, AdministeredToday ))
                            ]
                            ()
                ]
                ++ chwOnly
                    [ test "a CHW is not asked whether dose 4 is received today, and No to \"given previously\" enables Save" <|
                        \_ ->
                            let
                                child =
                                    bornWeeksAgo 17 |> withBirthDose
                            in
                            viewAfter child (entersDoses2And3 child ++ [ SaysNotGivenPreviously VaccineDoseFourth ])
                                |> Expect.all
                                    [ asksAboutDose VaccineDoseFourth
                                    , asQuery >> Query.hasNot [ text vaccinationQuestionToday ]
                                    , expectSaveEnabled
                                    ]
                    ]
            )
        , describe "For such a child, aged 10 to 13 weeks: after dose 2 is entered as given at least four weeks ago, the form asks about dose 3"
            ([ 10, 13 ]
                |> List.map
                    (\weeks ->
                        test ("aged " ++ String.fromInt weeks ++ " weeks, dose 2 given exactly four weeks ago") <|
                            \_ ->
                                viewAfter (bornWeeksAgo weeks |> withBirthDose)
                                    [ EntersAsGivenPreviously VaccineDoseSecond (Date.add Weeks -4 today) ]
                                    |> asksAboutDoseAndWaits VaccineDoseThird
                    )
                |> (::)
                    (test "aged 12 weeks, dose 2 given one day less than four weeks ago: nothing more is asked and Save is enabled" <|
                        \_ ->
                            viewAfter (bornWeeksAgo 12 |> withBirthDose)
                                [ EntersAsGivenPreviously VaccineDoseSecond (Date.add Days -27 today) ]
                                |> asksNothingMore
                    )
            )
        , describe "For such a child, aged 8 weeks (dose 2 is due from 6 weeks with a birth dose, from 10 without)"
            (test "after dose 2 is entered and deleted, the form asks about dose 2 again"
                (\_ ->
                    let
                        child =
                            bornWeeksAgo 8 |> withBirthDose

                        date =
                            atAge Weeks 6 child
                    in
                    viewAfter child [ EntersAsGivenPreviously VaccineDoseSecond date, Deletes VaccineDoseSecond date ]
                        |> asksAboutDoseAndWaits VaccineDoseSecond
                )
                :: nurseOnly
                    [ test "after the nurse says dose 2 is not received today, its questions stay and the reason is asked" <|
                        \_ ->
                            viewAfter (bornWeeksAgo 8 |> withBirthDose)
                                [ SaysNotGivenPreviously VaccineDoseSecond, SaysReceivesToday VaccineDoseSecond False ]
                                |> Expect.all
                                    [ asksAboutDoseAndWaits VaccineDoseSecond
                                    , asQuery >> Query.has [ class "why-not" ]
                                    ]
                    , test "a routine visit: after dose 2 is recorded as given today, Save is enabled" <|
                        \_ ->
                            let
                                child =
                                    bornWeeksAgo 8 |> withBirthDose
                            in
                            viewAfter child [ SaysNotGivenPreviously VaccineDoseSecond, SaysReceivesToday VaccineDoseSecond True ]
                                |> Expect.all
                                    [ showsDoses [ ( 1, atAge Days 2 child ), ( 2, today ) ]
                                    , expectSaveEnabled
                                    ]
                    ]
            )
        , describe "A child with no OPV dose within 14 days of birth is still expected to have three doses"
            (let
                -- Old enough for a fourth dose, four weeks after the third,
                -- were one expected.
                born =
                    bornWeeksAgo 19

                lateDoses =
                    [ ( VaccineDoseFirst, 6 ), ( VaccineDoseSecond, 10 ), ( VaccineDoseThird, 14 ) ]
             in
             [ test "no OPV dose on record: after three doses are entered, nothing more is asked and Save is enabled" <|
                \_ ->
                    viewAfter born (enters Weeks lateDoses born)
                        |> Expect.all
                            [ showsDoses [ ( 1, atAge Weeks 6 born ), ( 2, atAge Weeks 10 born ), ( 3, atAge Weeks 14 born ) ]
                            , asksNothingMore
                            ]
             , test "an earlier OPV record on which no dose was given is not a birth dose" <|
                \_ ->
                    let
                        child =
                            { born
                                | earlierVisits =
                                    [ ( page.programme
                                      , atAge Days 2 born
                                      , VaccinationValue EverySet.empty EverySet.empty NonAdministrationLackOfStock
                                      )
                                    ]
                            }
                    in
                    viewAfter child (enters Weeks lateDoses child)
                        |> asksNothingMore
             , test "first dose given at 6 weeks, at an earlier visit: after doses 2 and 3 are entered, nothing more is asked" <|
                \_ ->
                    let
                        child =
                            withEarlierDose page.programme VaccineDoseFirst (atAge Weeks 6 born) born
                    in
                    viewAfter child (enters Weeks (List.drop 1 lateDoses) child)
                        |> Expect.all
                            [ showsDoses [ ( 1, atAge Weeks 6 child ), ( 2, atAge Weeks 10 child ), ( 3, atAge Weeks 14 child ) ]
                            , asksNothingMore
                            ]
             , test "first dose given 15 days after birth, at an earlier visit: after doses 2 and 3 are entered, nothing more is asked" <|
                \_ ->
                    let
                        child =
                            withEarlierDose page.programme VaccineDoseFirst (atAge Days 15 born) born
                    in
                    viewAfter child (enters Weeks (List.drop 1 lateDoses) child)
                        |> asksNothingMore
             ]
            )
        , describe "If the only birth dose was entered at this visit and is then deleted on the form, three doses are expected again"
            (let
                born =
                    bornWeeksAgo 19

                birthDoseDate =
                    atAge Days 2 born

                withSavedBirthDose =
                    withSavedToday [ ( VaccineDoseFirst, birthDoseDate ) ] born

                deletesBirthDose =
                    Deletes VaccineDoseFirst birthDoseDate

                entersThreeLateDoses =
                    enters Weeks [ ( VaccineDoseFirst, 6 ), ( VaccineDoseSecond, 10 ), ( VaccineDoseThird, 14 ) ] born

                expectThreeDoses =
                    Expect.all
                        [ showsDoses [ ( 1, atAge Weeks 6 born ), ( 2, atAge Weeks 10 born ), ( 3, atAge Weeks 14 born ) ]
                        , asksNothingMore
                        ]
             in
             [ test "until it is deleted, four are expected: after doses 2 and 3 are entered, the form asks about dose 4" <|
                \_ ->
                    viewAfter born (EntersAsGivenPreviously VaccineDoseFirst birthDoseDate :: entersDoses2And3 born)
                        |> asksAboutDoseAndWaits VaccineDoseFourth
             , test "until it is deleted, four are expected, with the birth dose saved and the form opened again" <|
                \_ ->
                    viewAfter withSavedBirthDose (entersDoses2And3 born)
                        |> asksAboutDose VaccineDoseFourth
             , test "never saved: once deleted the form asks about dose 1, and after three late doses nothing more" <|
                \_ ->
                    let
                        deleted =
                            [ EntersAsGivenPreviously VaccineDoseFirst birthDoseDate, deletesBirthDose ]
                    in
                    Expect.all
                        [ \_ -> viewAfter born deleted |> asksAboutDoseAndWaits VaccineDoseFirst
                        , \_ -> viewAfter born (deleted ++ entersThreeLateDoses) |> expectThreeDoses
                        ]
                        ()
             , test "saved at this visit: once deleted the form asks about dose 1, and after three late doses nothing more" <|
                \_ ->
                    Expect.all
                        [ \_ -> viewAfter withSavedBirthDose [ deletesBirthDose ] |> asksAboutDose VaccineDoseFirst
                        , \_ -> viewAfter withSavedBirthDose (deletesBirthDose :: entersThreeLateDoses) |> expectThreeDoses
                        ]
                        ()
             ]
            )
        ]
