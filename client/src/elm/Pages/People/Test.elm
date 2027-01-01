module Pages.People.Test exposing (all)

import App.Model
import AssocList as Dict
import Backend.Entities exposing (HealthCenterId, PersonId, PrenatalEncounterId, SessionId)
import Backend.FamilyEncounterParticipant.Model exposing (FamilyEncounterType(..), FamilyParticipantInitiator(..))
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.Person.Model exposing (Initiator(..), ParticipantDirectoryOperation(..))
import Backend.PrenatalActivity.Model
import Date
import EverySet
import Expect exposing (Expectation)
import GeoLocation.Model exposing (emptyGeoInfo)
import Gizra.NominalDate exposing (NominalDate)
import Pages.Page exposing (Page(..), SessionPage(..), UserPage(..))
import Pages.People.Fetch exposing (fetch)
import Pages.People.Model exposing (emptyModel)
import Pages.People.View
import Pages.Person.Model
import Pages.Person.View
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class)
import TestFixtures exposing (testPerson, testSyncManagerModel)
import Time
import Translate.Model exposing (Language(..))


sessionId : SessionId
sessionId =
    toEntityUuid "session-1"


personId : PersonId
personId =
    toEntityUuid "person-1"


fetchTest : Test
fetchTest =
    describe "Pages.People.Fetch.fetch"
        [ test "asks for the session when we came from a group encounter" <|
            -- The search results are filtered by the group's graduating age, which
            -- needs the session; without it every child is listed.
            \_ ->
                fetch Nothing (GroupEncounterOrigin sessionId) emptyModel
                    |> List.member (FetchSession sessionId)
                    |> Expect.equal True
        , test "does not ask for a session when we came from the participant directory" <|
            \_ ->
                fetch Nothing ParticipantDirectoryOrigin emptyModel
                    |> List.member (FetchSession sessionId)
                    |> Expect.equal False
        , test "still asks for what the page always needed" <|
            \_ ->
                fetch Nothing (GroupEncounterOrigin sessionId) emptyModel
                    |> Expect.all
                        [ List.member FetchHealthCenters >> Expect.equal True
                        , List.member FetchVillages >> Expect.equal True
                        ]
        , test "asks for the relationships of the person we add a relation to" <|
            -- Without them, people already related to that person are listed.
            \_ ->
                fetch (Just personId) ParticipantDirectoryOrigin emptyModel
                    |> Expect.all
                        [ List.member (FetchPerson personId) >> Expect.equal True
                        , List.member (FetchRelationshipsForPerson personId) >> Expect.equal True
                        ]
        ]


currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2026 Time.Dec 23


healthCenterId : HealthCenterId
healthCenterId =
    toEntityUuid "health-center-1"


prenatalEncounterId : PrenatalEncounterId
prenatalEncounterId =
    toEntityUuid "prenatal-encounter-1"


familyNutritionOrigin : Initiator
familyNutritionOrigin =
    FamilyEncounterOrigin NutritionEncounter


newbornEnrolmentOrigin : Initiator
newbornEnrolmentOrigin =
    PrenatalNextStepsNewbornEnrolmentOrigin currentDate prenatalEncounterId


{-| The mother is loaded, and has no children yet.
-}
motherDb : ModelIndexedDb
motherDb =
    { emptyModelIndexedDb
        | people = Dict.fromList [ ( personId, Success testPerson ) ]
        , relationshipsByPerson = Dict.fromList [ ( personId, Success Dict.empty ) ]
        , participantsByPerson = Dict.fromList [ ( personId, Success Dict.empty ) ]
        , clinics = Success Dict.empty
    }


{-| The Back arrow of the search page, opened from the given origin by a CHW,
sends the user to the given page.
-}
expectSearchBack : Initiator -> Maybe PersonId -> ModelIndexedDb -> Page -> Expectation
expectSearchBack initiator relation db page =
    Pages.People.View.view English currentDate SiteRwanda healthCenterId Nothing True initiator relation testSyncManagerModel db emptyModel
        |> Query.fromHtml
        |> Query.find [ class "link-back" ]
        |> Event.simulate Event.click
        |> Event.expect (Pages.People.Model.SetActivePage page)


{-| The Back arrow of the registration form, opened in Family Nutrition,
sends the user to the given page.
-}
expectRegistrationBack : Maybe PersonId -> Page -> Expectation
expectRegistrationBack relation page =
    Pages.Person.View.viewCreateEditForm English
        currentDate
        Nothing
        SiteRwanda
        EverySet.empty
        emptyGeoInfo
        Dict.empty
        Nothing
        True
        (CreatePerson relation)
        familyNutritionOrigin
        (Pages.Person.Model.emptyCreateModel SiteRwanda)
        motherDb
        |> Query.fromHtml
        |> Query.find [ class "link-back" ]
        |> Event.simulate Event.click
        |> Event.expect (Pages.Person.Model.SetActivePage page)


{-| The mother's page as Family Nutrition opens it.
-}
motherPage : Query.Single App.Model.Msg
motherPage =
    Pages.Person.View.view English currentDate SiteRwanda True familyNutritionOrigin personId motherDb
        |> Query.fromHtml


searchBackTest : Test
searchBackTest =
    describe "Pages.People.View: Back from the search page"
        [ test "Family Nutrition, with a mother: opens the page of that mother, still within Family Nutrition" <|
            \_ ->
                expectSearchBack familyNutritionOrigin
                    (Just personId)
                    motherDb
                    (UserPage (PersonPage personId familyNutritionOrigin))
        , test "Family Nutrition, with a mother who is not loaded yet: opens the page of that mother" <|
            -- After a reload of the search page, Back is usable before the
            -- mother has been read from the device.
            \_ ->
                expectSearchBack familyNutritionOrigin
                    (Just personId)
                    emptyModelIndexedDb
                    (UserPage (PersonPage personId familyNutritionOrigin))
        , test "Family Nutrition, without a mother: opens the Family Nutrition participants page" <|
            \_ ->
                expectSearchBack familyNutritionOrigin
                    Nothing
                    emptyModelIndexedDb
                    (UserPage (FamilyEncounterParticipantsPage NutritionEncounter))
        , test "Participant Directory, without a person: opens the home page" <|
            \_ ->
                expectSearchBack ParticipantDirectoryOrigin Nothing emptyModelIndexedDb PinCodePage
        , test "Participant Directory, with a person: opens the page of that person" <|
            \_ ->
                expectSearchBack ParticipantDirectoryOrigin
                    (Just personId)
                    motherDb
                    (UserPage (PersonPage personId ParticipantDirectoryOrigin))
        , test "group session, without a person: opens the attendance page of the session" <|
            \_ ->
                expectSearchBack (GroupEncounterOrigin sessionId)
                    Nothing
                    emptyModelIndexedDb
                    (UserPage (SessionPage sessionId AttendancePage))
        , test "group session, with a person: opens the page of that person" <|
            \_ ->
                expectSearchBack (GroupEncounterOrigin sessionId)
                    (Just personId)
                    motherDb
                    (UserPage (PersonPage personId (GroupEncounterOrigin sessionId)))
        , test "newborn enrolment, with the mother: opens Next Steps of the antenatal visit" <|
            \_ ->
                expectSearchBack newbornEnrolmentOrigin
                    (Just personId)
                    motherDb
                    (UserPage (PrenatalActivityPage prenatalEncounterId Backend.PrenatalActivity.Model.NextSteps))
        , test "newborn enrolment, without the mother: opens Next Steps of the antenatal visit" <|
            \_ ->
                expectSearchBack newbornEnrolmentOrigin
                    Nothing
                    emptyModelIndexedDb
                    (UserPage (PrenatalActivityPage prenatalEncounterId Backend.PrenatalActivity.Model.NextSteps))
        ]


registrationBackTest : Test
registrationBackTest =
    describe "Pages.Person.View: Back from the registration form in Family Nutrition"
        [ test "registering a child: opens the search page of the same mother" <|
            -- Back from that search page is covered by `searchBackTest`.
            \_ ->
                expectRegistrationBack (Just personId)
                    (UserPage (PersonsPage (Just personId) familyNutritionOrigin))
        , test "registering a mother: opens the Family Nutrition participants page" <|
            \_ ->
                expectRegistrationBack Nothing
                    (UserPage (FamilyEncounterParticipantsPage NutritionEncounter))
        ]


{-| The page that Back must lead to is only right if it is the one with these
two buttons, so they are pinned here for the same person and origin.
-}
motherPageTest : Test
motherPageTest =
    describe "Pages.Person.View: the mother's page within Family Nutrition"
        [ test "the button for adding a child is there, and opens the search page for this mother" <|
            \_ ->
                motherPage
                    |> Query.find [ class "add-participant-icon-wrapper" ]
                    |> Event.simulate Event.click
                    |> Event.expect
                        (App.Model.SetActivePage
                            (UserPage (PersonsPage (Just personId) familyNutritionOrigin))
                        )
        , test "the Continue button is there, and opens the Family Nutrition visit page of this mother" <|
            \_ ->
                motherPage
                    |> Query.find [ class "register-actions" ]
                    |> Query.find [ class "button" ]
                    |> Event.simulate Event.click
                    |> Event.expect
                        (App.Model.SetActivePage
                            (UserPage (FamilyNutritionParticipantPage InitiatorParticipantsPage personId))
                        )
        ]


all : Test
all =
    describe "Pages.People"
        [ fetchTest
        , motherPageTest
        , registrationBackTest
        , searchBackTest
        ]
