module Pages.Person.Test exposing (all)

import App.Model
import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (AcuteIllnessEncounterId, IndividualEncounterParticipantId, PersonId, PrenatalEncounterId, SessionId)
import Backend.FamilyEncounterParticipant.Model
import Backend.Fetch exposing (shouldFetch)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant, IndividualEncounterParticipantOutcome(..), IndividualEncounterType(..), PregnancyOutcome(..))
import Backend.Measurement.Model exposing (emptyPrenatalMeasurements)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.Person.Form exposing (PersonForm, emptyCreateForm, emptyEditForm, validatePerson)
import Backend.Person.Model exposing (Initiator(..), ParticipantDirectoryOperation(..), Person)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounter, PrenatalEncounterType(..), emptyPrenatalEncounter)
import Backend.Utils exposing (updatePersonCaches)
import Date
import Expect exposing (Expectation)
import Form
import Form.Field
import GeoLocation.Model exposing (GeoInfo, GeoLocation, GeoLocationId)
import GeoLocation.Utils exposing (getGeoInfo, getReverseGeoInfo)
import Gizra.NominalDate exposing (NominalDate)
import Http
import Pages.Person.Fetch exposing (fetchForCreateOrEdit, fetchNationalIdCheck)
import Pages.Person.Model
import Pages.Person.Update
import Pages.Person.Utils exposing (nationalIdCheckPending)
import Pages.Prenatal.Activity.Types exposing (NextStepsTask(..))
import Pages.Prenatal.Activity.Utils exposing (nextStepsTaskCompleted, resolveNextStepsTasks)
import Pages.Prenatal.Encounter.Utils exposing (generateAssembledData)
import RemoteData exposing (RemoteData(..), WebData)
import Restful.Endpoint exposing (fromEntityId, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures
import Time


sessionId : SessionId
sessionId =
    toEntityUuid "session-1"


relatedId : PersonId
relatedId =
    toEntityUuid "person-1"


fetchForCreateOrEditTest : Test
fetchForCreateOrEditTest =
    describe "Pages.Person.Fetch.fetchForCreateOrEdit"
        [ test "asks for the session when we came from a group encounter" <|
            -- The form limits the birth date by the group's age range, which it
            -- can only do with the session in hand.
            \_ ->
                fetchForCreateOrEdit Nothing (GroupEncounterOrigin sessionId) emptyModelIndexedDb
                    |> List.member (FetchSession sessionId)
                    |> Expect.equal True
        , test "asks for the session when registering a relative of someone" <|
            \_ ->
                fetchForCreateOrEdit (Just relatedId) (GroupEncounterOrigin sessionId) emptyModelIndexedDb
                    |> List.member (FetchSession sessionId)
                    |> Expect.equal True
        , test "does not ask for a session when we came from the participant directory" <|
            \_ ->
                fetchForCreateOrEdit Nothing ParticipantDirectoryOrigin emptyModelIndexedDb
                    |> List.member (FetchSession sessionId)
                    |> Expect.equal False
        , test "still asks for what the form always needed" <|
            \_ ->
                fetchForCreateOrEdit Nothing (GroupEncounterOrigin sessionId) emptyModelIndexedDb
                    |> Expect.all
                        [ List.member FetchHealthCenters >> Expect.equal True
                        , List.member FetchVillages >> Expect.equal True
                        , List.member FetchClinics >> Expect.equal True
                        ]
        ]



-- NEWBORN ENROLMENT FROM PRENATAL NEXT STEPS
--
-- On a CHW postpartum visit after a live birth, Next Steps -> Enrol newborn
-- opens the person create page with the mother as the related person and the
-- `PrenatalNextStepsNewbornEnrolmentOrigin` initiator. On Save the app links
-- the baby to the pregnancy by reading the visit (prenatal encounter) from
-- memory, finding its pregnancy (the individual encounter participant), and
-- updating that participant, which must also be in memory.
--
-- The app keeps in memory only what the current page keeps asking for: data
-- nobody asks for for five minutes is dropped, and a reload starts with
-- nothing. So while the registration form is open, the page itself has to
-- keep asking for the visit and for its pregnancy, whatever the state of the
-- cache. These tests read the page's request list in each cache state the
-- form can meet:
--
--   - both loaded (the form was just opened from Next Steps, and it must keep
--     them alive however long it stays open);
--   - nothing loaded (just after a reload, or after both were dropped);
--   - the visit loaded but not its pregnancy (the step after a reload, once
--     the visit has arrived and names its pregnancy);
--   - the visit or the pregnancy still loading.
--
-- A request for one id may be made with either the single or the list form
-- of the fetch message; both keep the record in memory, so both are accepted.


newbornBirthDate : NominalDate
newbornBirthDate =
    Date.fromCalendarDate 2026 Time.Oct 30


visitDate : NominalDate
visitDate =
    Date.fromCalendarDate 2026 Time.Nov 2


motherId : PersonId
motherId =
    toEntityUuid "mother-1"


babyId : PersonId
babyId =
    toEntityUuid "baby-1"


visitId : PrenatalEncounterId
visitId =
    toEntityUuid "postpartum-visit-1"


pregnancyId : IndividualEncounterParticipantId
pregnancyId =
    toEntityUuid "pregnancy-1"


{-| Some other pregnancy, to check that the page asks for the one the visit
names rather than any pregnancy it happens to know about.
-}
otherPregnancyId : IndividualEncounterParticipantId
otherPregnancyId =
    toEntityUuid "pregnancy-other"


contactsTracingEncounterId : AcuteIllnessEncounterId
contactsTracingEncounterId =
    toEntityUuid "acute-illness-encounter-1"


newbornEnrolment : Initiator
newbornEnrolment =
    PrenatalNextStepsNewbornEnrolmentOrigin newbornBirthDate visitId


{-| The CHW postpartum visit the Enrol newborn task was opened from.
-}
postpartumVisit : PrenatalEncounter
postpartumVisit =
    emptyPrenatalEncounter pregnancyId visitDate ChwPostpartumEncounter Nothing


{-| The mother's pregnancy, concluded with a live birth, and with no newborn
linked yet.
-}
pregnancy : IndividualEncounterParticipant
pregnancy =
    let
        base =
            TestFixtures.testParticipant (Date.add Date.Months -9 visitDate) AntenatalEncounter
    in
    { base
        | person = motherId
        , dateConcluded = Just newbornBirthDate
        , outcome = Just (Pregnancy OutcomeLiveAtTerm)
    }


withVisit : WebData PrenatalEncounter -> ModelIndexedDb -> ModelIndexedDb
withVisit visit db =
    { db | prenatalEncounters = Dict.insert visitId visit db.prenatalEncounters }


withPregnancy : IndividualEncounterParticipantId -> WebData IndividualEncounterParticipant -> ModelIndexedDb -> ModelIndexedDb
withPregnancy id participant db =
    { db | individualParticipants = Dict.insert id participant db.individualParticipants }


{-| The cache as it is when the CHW taps Enrol newborn: Next Steps had the
visit and its pregnancy loaded.
-}
dbWithVisitAndPregnancy : ModelIndexedDb
dbWithVisitAndPregnancy =
    emptyModelIndexedDb
        |> withVisit (Success postpartumVisit)
        |> withPregnancy pregnancyId (Success pregnancy)


asksForVisit : PrenatalEncounterId -> List MsgIndexedDb -> Bool
asksForVisit id =
    List.any
        (\msg ->
            case msg of
                FetchPrenatalEncounter requested ->
                    requested == id

                FetchPrenatalEncounters requested ->
                    List.member id requested

                _ ->
                    False
        )


asksForPregnancy : IndividualEncounterParticipantId -> List MsgIndexedDb -> Bool
asksForPregnancy id =
    List.any
        (\msg ->
            case msg of
                FetchIndividualEncounterParticipant requested ->
                    requested == id

                FetchIndividualEncounterParticipants requested ->
                    List.member id requested

                _ ->
                    False
        )


newbornEnrolmentFetchTest : Test
newbornEnrolmentFetchTest =
    describe "Enrol newborn: the registration form keeps the visit and its pregnancy in memory"
        [ test "Registering the baby from Enrol newborn links it to the pregnancy, however long the registration form was open before Save" <|
            -- The form was opened from Next Steps with the visit and its
            -- pregnancy in memory. Every time the app checks what is wanted,
            -- the form has to ask for both again, or they are dropped five
            -- minutes later and Save can no longer link the baby.
            \_ ->
                fetchForCreateOrEdit (Just motherId) newbornEnrolment dbWithVisitAndPregnancy
                    |> Expect.all
                        [ asksForVisit visitId >> Expect.equal True
                        , asksForPregnancy pregnancyId >> Expect.equal True
                        ]
        , test "The same holds when the app reloads while the registration form is open, and the baby is then saved" <|
            -- Straight after a reload nothing is in memory. The form only
            -- knows the visit id, so it has to ask for the visit first.
            \_ ->
                fetchForCreateOrEdit (Just motherId) newbornEnrolment emptyModelIndexedDb
                    |> asksForVisit visitId
                    |> Expect.equal True
        , test "after a reload, once the visit has arrived, asks for the pregnancy the visit names" <|
            -- The second step after a reload: the visit is back and names its
            -- pregnancy, which is not loaded yet. Another pregnancy is known,
            -- to make sure it is the visit's own that gets asked for.
            \_ ->
                emptyModelIndexedDb
                    |> withVisit (Success postpartumVisit)
                    |> withPregnancy otherPregnancyId (Success pregnancy)
                    |> fetchForCreateOrEdit (Just motherId) newbornEnrolment
                    |> asksForPregnancy pregnancyId
                    |> Expect.equal True
        , test "keeps asking for the visit while it is still loading" <|
            \_ ->
                emptyModelIndexedDb
                    |> withVisit Loading
                    |> fetchForCreateOrEdit (Just motherId) newbornEnrolment
                    |> asksForVisit visitId
                    |> Expect.equal True
        , test "keeps asking for the visit and the pregnancy while the pregnancy is still loading" <|
            \_ ->
                emptyModelIndexedDb
                    |> withVisit (Success postpartumVisit)
                    |> withPregnancy pregnancyId Loading
                    |> fetchForCreateOrEdit (Just motherId) newbornEnrolment
                    |> Expect.all
                        [ asksForVisit visitId >> Expect.equal True
                        , asksForPregnancy pregnancyId >> Expect.equal True
                        ]
        , test "keeps asking for the visit and the pregnancy after a newborn is already linked" <|
            -- The other shape of `newborn`. Nothing about the request list
            -- should depend on it: the page must keep reaching the same
            -- pregnancy whether or not it already holds a link.
            \_ ->
                emptyModelIndexedDb
                    |> withVisit (Success postpartumVisit)
                    |> withPregnancy pregnancyId (Success { pregnancy | newborn = Just babyId })
                    |> fetchForCreateOrEdit (Just motherId) newbornEnrolment
                    |> Expect.all
                        [ asksForVisit visitId >> Expect.equal True
                        , asksForPregnancy pregnancyId >> Expect.equal True
                        ]
        , test "still asks for the mother and for what the form always needed" <|
            -- The mother is the related person; Save creates the
            -- mother-child relationship from her.
            \_ ->
                fetchForCreateOrEdit (Just motherId) newbornEnrolment dbWithVisitAndPregnancy
                    |> Expect.all
                        [ List.member (FetchPerson motherId) >> Expect.equal True
                        , List.member FetchHealthCenters >> Expect.equal True
                        , List.member FetchVillages >> Expect.equal True
                        , List.member FetchClinics >> Expect.equal True
                        ]
        ]


{-| The requests every create/edit form makes without a related person or a
group session.
-}
baseRequests : List MsgIndexedDb
baseRequests =
    [ FetchHealthCenters, FetchVillages, FetchClinics ]


{-| Same requests in any order, each once.
-}
expectSameRequests : List MsgIndexedDb -> List MsgIndexedDb -> Expectation
expectSameRequests expected actual =
    Expect.all
        [ \_ -> Expect.equal (List.length expected) (List.length actual)
        , \_ -> Expect.equal [] (List.filter (\msg -> not (List.member msg actual)) expected)
        , \_ -> Expect.equal [] (List.filter (\msg -> not (List.member msg expected)) actual)
        ]
        ()


otherOriginsTest : Test
otherOriginsTest =
    let
        -- The visit and its pregnancy sit in memory, as they would if the CHW
        -- had been on Next Steps earlier. Registering from anywhere else must
        -- neither ask for them nor otherwise change what it asks for.
        db =
            dbWithVisitAndPregnancy

        criterion =
            "Registering a person from anywhere else (a group session, the participant directory, adding a family member) works as before"
    in
    describe criterion
        [ test (criterion ++ ": group session") <|
            \_ ->
                fetchForCreateOrEdit Nothing (GroupEncounterOrigin sessionId) db
                    |> expectSameRequests (baseRequests ++ [ FetchSession sessionId ])
        , test (criterion ++ ": participant directory") <|
            \_ ->
                fetchForCreateOrEdit Nothing ParticipantDirectoryOrigin db
                    |> expectSameRequests baseRequests
        , test (criterion ++ ": adding a family member") <|
            -- Adding a relative of the mother from the participant directory
            -- (also what editing her asks for): the related person is the
            -- mother, as with Enrol newborn, but the origin is not a visit.
            \_ ->
                fetchForCreateOrEdit (Just motherId) ParticipantDirectoryOrigin db
                    |> expectSameRequests (baseRequests ++ [ FetchPerson motherId ])
        , test "adding a family member to someone in a group session" <|
            \_ ->
                fetchForCreateOrEdit (Just motherId) (GroupEncounterOrigin sessionId) db
                    |> expectSameRequests (baseRequests ++ [ FetchPerson motherId, FetchSession sessionId ])
        , test "registering from an individual encounter" <|
            \_ ->
                fetchForCreateOrEdit Nothing (IndividualEncounterOrigin AntenatalEncounter) db
                    |> expectSameRequests baseRequests
        , test "registering a contact from acute illness contacts tracing" <|
            \_ ->
                fetchForCreateOrEdit Nothing (AcuteIllnessContactsTracingActivityOrigin contactsTracingEncounterId) db
                    |> expectSameRequests baseRequests
        , test "registering from a family encounter" <|
            \_ ->
                fetchForCreateOrEdit Nothing (FamilyEncounterOrigin Backend.FamilyEncounterParticipant.Model.NutritionEncounter) db
                    |> expectSameRequests baseRequests
        ]


{-| The cache Next Steps reads after Save: the visit, its measurements, its
pregnancy (with or without the newborn linked) and the mother.
-}
nextStepsDb : IndividualEncounterParticipant -> ModelIndexedDb
nextStepsDb participant =
    let
        db =
            emptyModelIndexedDb
                |> withVisit (Success postpartumVisit)
                |> withPregnancy pregnancyId (Success participant)
    in
    { db
        | prenatalMeasurements = Dict.singleton visitId (Success emptyPrenatalMeasurements)
        , people = Dict.singleton motherId (Success TestFixtures.testPerson)
    }


{-| Whether Next Steps offers the Enrol newborn task, and whether it reads it
as done, the way the page reads them: from the data assembled out of the cache.
-}
enrolNewbornTask : IndividualEncounterParticipant -> Maybe ( Bool, Bool )
enrolNewbornTask participant =
    generateAssembledData visitId (nextStepsDb participant)
        |> RemoteData.toMaybe
        |> Maybe.map
            (\assembled ->
                ( List.member NextStepsNewbornEnrolment (resolveNextStepsTasks visitDate assembled)
                , nextStepsTaskCompleted visitDate assembled NextStepsNewbornEnrolment
                )
            )


nextStepsAfterSaveTest : Test
nextStepsAfterSaveTest =
    describe "Next Steps after Enrol newborn"
        [ test "After Save, back on Next Steps, the Enrol newborn task shows as done and no longer offers to register a baby" <|
            -- Once Save has linked the baby to the pregnancy, Next Steps reads
            -- the task as done. The Enrol newborn button is enabled only while
            -- the pregnancy has no newborn, the same condition as "not done".
            \_ ->
                enrolNewbornTask { pregnancy | newborn = Just babyId }
                    |> Expect.equal (Just ( True, True ))
        , test "before Save, the Enrol newborn task is offered and not done" <|
            \_ ->
                enrolNewbornTask pregnancy
                    |> Expect.equal (Just ( True, False ))
        ]


all : Test
all =
    describe "Pages.Person"
        [ fetchForCreateOrEditTest
        , newbornEnrolmentFetchTest
        , otherOriginsTest
        , nextStepsAfterSaveTest
        , rememberedRequestsTest
        , nationalIdDuplicateWarningTest
        , nationalIdSyncBeforeSaveTest
        , nationalIdCheckRunningTest
        , nationalIdChangedTest
        , nationalIdCheckFailedTest
        , nationalIdNotCheckableTest
        , nationalIdNoMatchTest
        , editPersonUnchangedTest
        , nationalIdSameIdOnlyTest
        , nationalIdStartsWithOnlyTest
        , nationalIdSeveralResultsTest
        , nationalIdCaseTest
        , nationalIdSpacesTest
        , nationalIdRwandaUnchangedTest
        , nationalIdAnyLengthTest
        , nationalIdAnyLengthCaseAndSpacesTest
        , nationalIdAnyLengthStartsWithOnlyTest
        , nationalIdAnyLengthManyResultsTest
        , nationalIdAnyLengthSaveWaitsTest
        , nationalIdEmptyNotCheckedTest
        , nationalIdRwandaLengthUnchangedTest
        ]


{-| The app forgets an entity five minutes after the last request for it by
id, so the page must ask with the single-entity requests, not the list ones.
-}
rememberedRequestsTest : Test
rememberedRequestsTest =
    let
        requests =
            fetchForCreateOrEdit (Just motherId) newbornEnrolment dbWithVisitAndPregnancy
    in
    describe "Enrol newborn: the requests that keep the visit and the pregnancy remembered"
        [ test "asks for the visit by its id" <|
            \_ ->
                List.member (FetchPrenatalEncounter visitId) requests
                    |> Expect.equal True
        , test "asks for the pregnancy by its id" <|
            \_ ->
                List.member (FetchIndividualEncounterParticipant pregnancyId) requests
                    |> Expect.equal True
        ]



-- NATIONAL ID DUPLICATE WARNING ON REGISTRATION
--
-- When a new person is registered, the national ID typed into the form is
-- searched among existing people, and Save reads the stored result of that
-- search: a match opens the duplicate warning naming the existing person, no
-- match saves straight away. Every person record that arrives by sync empties
-- the stored search results, so Save can find no result at all.
--
-- These tests drive the registration page's pure parts: the request list the
-- page hands to the app's fetch loop (`fetchNationalIdCheck`, filtered by
-- `shouldFetch` the way the loop filters it), whether Save waits
-- (`nationalIdCheckPending`), and the page's own update on Save. The search
-- is simulated the way the device runs it: for each ID the page asked for, it
-- stores the people from `registeredPeople` whose ID STARTS WITH that text,
-- ignoring upper and lower case (`deviceSearch`).


registrationDate : NominalDate
registrationDate =
    Date.fromCalendarDate 2026 Time.Dec 8


{-| A valid Rwandan national ID: 16 digits.
-}
rwandaId : String
rwandaId =
    "1199880012345678"


otherRwandaId : String
otherRwandaId =
    "1199880087654321"


{-| Burundi takes any text as the ID. Long enough to be searched.
-}
burundiId : String
burundiId =
    "BU-0001234567890"


existingPersonId : PersonId
existingPersonId =
    toEntityUuid "existing-person"


existingPerson : Person
existingPerson =
    { testPerson | name = "Existing Person", firstName = "Existing", secondName = "Person", nationalIdNumber = Just rwandaId }


existingBurundiPersonId : PersonId
existingBurundiPersonId =
    toEntityUuid "existing-burundi-person"


existingBurundiPerson : Person
existingBurundiPerson =
    { testPerson | name = "Existing Burundian", firstName = "Existing", secondName = "Burundian", nationalIdNumber = Just burundiId }


{-| Someone unrelated to the registration, arriving by sync.
-}
syncedPersonId : PersonId
syncedPersonId =
    toEntityUuid "synced-person"


syncedPerson : Person
syncedPerson =
    { testPerson | name = "Synced Person", firstName = "Synced", secondName = "Person" }


editedPersonId : PersonId
editedPersonId =
    toEntityUuid "edited-person"


testPerson : Person
testPerson =
    TestFixtures.testPerson


registeredPeople : List ( PersonId, Person )
registeredPeople =
    [ ( existingPersonId, existingPerson )
    , ( existingBurundiPersonId, existingBurundiPerson )
    ]


searchResultFor : String -> Dict PersonId Person
searchResultFor nationalId =
    deviceSearch registeredPeople nationalId
        |> Dict.fromList


{-| The search the device runs for a national ID: every person whose ID starts
with the searched text, ignoring upper and lower case. Typing
"BU-0001234567890" finds "BU-0001234567890", "bu-0001234567890" and
"BU-00012345678901" alike. People are kept in the order given.
-}
deviceSearch : List ( PersonId, Person ) -> String -> List ( PersonId, Person )
deviceSearch people nationalId =
    List.filter
        (\( _, person ) ->
            person.nationalIdNumber
                |> Maybe.map (String.toLower >> String.startsWith (String.toLower nationalId))
                |> Maybe.withDefault False
        )
        people


withSearch : String -> WebData (Dict PersonId Person) -> ModelIndexedDb -> ModelIndexedDb
withSearch nationalId data db =
    { db | personSearchesByNationalId = Dict.insert nationalId data db.personSearchesByNationalId }


{-| The search for this ID has come back from the backend.
-}
checked : String -> ModelIndexedDb -> ModelIndexedDb
checked nationalId =
    withSearch nationalId (Success (searchResultFor nationalId))


{-| A person record arrives by sync.
-}
syncArrives : ModelIndexedDb -> ModelIndexedDb
syncArrives =
    updatePersonCaches syncedPersonId syncedPerson


{-| The IDs the page asks to search, keeping only the requests the app's fetch
loop would actually send.
-}
neededChecks : Site -> ModelIndexedDb -> PersonForm -> List String
neededChecks site db form =
    fetchNationalIdCheck site form
        |> List.filter (shouldFetch (Time.millisToPosix 0) db)
        |> nationalIdSearches


nationalIdSearches : List MsgIndexedDb -> List String
nationalIdSearches =
    List.filterMap
        (\msg ->
            case msg of
                FetchPeopleByNationalId nationalId ->
                    Just (String.trim nationalId)

                _ ->
                    Nothing
        )


{-| One pass of the fetch loop: every search the page asks for is sent and
comes back.
-}
runFetchLoop : Site -> PersonForm -> ModelIndexedDb -> ModelIndexedDb
runFetchLoop site form db =
    neededChecks site db form
        |> List.foldl checked db


firstGeoId : (GeoInfo -> Dict GeoLocationId GeoLocation) -> Site -> String
firstGeoId level site =
    getGeoInfo site
        |> level
        |> Dict.keys
        |> List.head
        |> Maybe.map (fromEntityId >> String.fromInt)
        |> Maybe.withDefault ""


{-| Everything an adult's registration needs, apart from the national ID.
-}
completedFieldsWithoutId : Site -> List ( String, String )
completedFieldsWithoutId site =
    [ ( Backend.Person.Form.firstName, "Jane" )
    , ( Backend.Person.Form.secondName, "Doe" )
    , ( Backend.Person.Form.birthDate, "1990-01-01" )
    , ( Backend.Person.Form.gender, "female" )
    , ( Backend.Person.Form.educationLevel, "3" )
    , ( Backend.Person.Form.maritalStatus, "married" )
    , ( Backend.Person.Form.healthCenter, "health-center-1" )
    , ( Backend.Person.Form.province, firstGeoId .provinces site )
    , ( Backend.Person.Form.district, firstGeoId .districts site )
    , ( Backend.Person.Form.sector, firstGeoId .sectors site )
    , ( Backend.Person.Form.cell, firstGeoId .cells site )
    , ( Backend.Person.Form.village, firstGeoId .villages site )
    ]


typeInto : ParticipantDirectoryOperation -> Site -> List ( String, String ) -> PersonForm -> PersonForm
typeInto operation site entries form =
    List.foldl
        (\( name, value ) ->
            Form.update (validatePerson site Nothing operation (Just registrationDate))
                (Form.Input name Form.Text (Form.Field.String value))
        )
        form
        entries


registrationFormWithoutId : Site -> PersonForm
registrationFormWithoutId site =
    typeInto (CreatePerson Nothing) site (completedFieldsWithoutId site) (emptyCreateForm site)


registrationForm : Site -> String -> PersonForm
registrationForm site nationalId =
    retype site nationalId (registrationFormWithoutId site)


{-| Types a new value over the national ID already in the form.
-}
retype : Site -> String -> PersonForm -> PersonForm
retype site nationalId =
    typeInto (CreatePerson Nothing) site [ ( Backend.Person.Form.nationalIdNumber, nationalId ) ]


editForm : String -> PersonForm
editForm nationalId =
    typeInto (EditPerson editedPersonId)
        SiteRwanda
        (completedFieldsWithoutId SiteRwanda ++ [ ( Backend.Person.Form.nationalIdNumber, nationalId ) ])
        (emptyEditForm SiteRwanda)


{-| What tapping Save led to.
-}
type SaveOutcome
    = HeldBack
    | Patched
    | Posted
    | Rejected
    | Warned Person


tapSave : ParticipantDirectoryOperation -> Site -> ModelIndexedDb -> PersonForm -> SaveOutcome
tapSave operation site db form =
    let
        emptyModel =
            case operation of
                CreatePerson _ ->
                    Pages.Person.Model.emptyCreateModel site

                EditPerson _ ->
                    Pages.Person.Model.emptyEditModel site

        ( updated, _, appMsgs ) =
            Pages.Person.Update.update registrationDate
                site
                (getReverseGeoInfo (getGeoInfo site))
                Nothing
                Nothing
                False
                db
                (Pages.Person.Model.MsgForm operation ParticipantDirectoryOrigin Form.Submit)
                { emptyModel | form = form }

        sends predicate =
            List.any
                (\msg ->
                    case msg of
                        App.Model.MsgIndexedDb dbMsg ->
                            predicate dbMsg

                        _ ->
                            False
                )
                appMsgs

        isPost dbMsg =
            case dbMsg of
                PostPerson _ _ _ ->
                    True

                _ ->
                    False

        isPatch dbMsg =
            case dbMsg of
                PatchPerson _ _ _ ->
                    True

                _ ->
                    False
    in
    case updated.dialogState of
        Just ( suspect, _ ) ->
            Warned suspect

        Nothing ->
            if sends isPost then
                Posted

            else if sends isPatch then
                Patched

            else if List.isEmpty appMsgs then
                HeldBack

            else
                Rejected


tapRegistrationSave : Site -> ModelIndexedDb -> PersonForm -> SaveOutcome
tapRegistrationSave =
    tapSave (CreatePerson Nothing)


{-| Checks the fixture forms are complete, so a `Posted` or `Warned` outcome
is never lost to a validation error.
-}
expectValid : PersonForm -> Expectation
expectValid form =
    Form.getOutput form
        |> Expect.notEqual Nothing


nationalIdDuplicateWarningTest : Test
nationalIdDuplicateWarningTest =
    describe "Registration national ID check: Registering a new person with the national ID of an existing person and tapping Save shows the duplicate warning naming the existing person"
        [ test "Registering a new person with the national ID of an existing person and tapping Save shows the duplicate warning naming the existing person" <|
            -- The check for the typed ID has come back with the existing person.
            \_ ->
                tapRegistrationSave SiteRwanda (checked rwandaId emptyModelIndexedDb) (registrationForm SiteRwanda rwandaId)
                    |> Expect.equal (Warned existingPerson)
        , test "the check the page asks for, once it comes back, leads Save to the warning" <|
            -- Nothing stored yet: the fetch loop sends what the page asks for.
            \_ ->
                let
                    form =
                        registrationForm SiteRwanda rwandaId
                in
                tapRegistrationSave SiteRwanda (runFetchLoop SiteRwanda form emptyModelIndexedDb) form
                    |> Expect.equal (Warned existingPerson)
        , test "the fixture registration forms are complete" <|
            \_ ->
                Expect.all
                    [ \_ -> expectValid (registrationForm SiteRwanda rwandaId)
                    , \_ -> expectValid (registrationForm SiteBurundi burundiId)
                    , \_ -> expectValid (registrationFormWithoutId SiteRwanda)
                    , \_ -> expectValid (editForm rwandaId)
                    ]
                    ()
        , test "the page asks for the typed ID to be checked when nothing is stored for it" <|
            \_ ->
                neededChecks SiteRwanda emptyModelIndexedDb (registrationForm SiteRwanda rwandaId)
                    |> Expect.equal [ rwandaId ]
        , test "a site that is not Rwanda: a free-text ID of an existing person shows the warning" <|
            \_ ->
                tapRegistrationSave SiteBurundi (checked burundiId emptyModelIndexedDb) (registrationForm SiteBurundi burundiId)
                    |> Expect.equal (Warned existingBurundiPerson)
        , test "a site that is not Rwanda: the check the page asks for leads Save to the warning" <|
            \_ ->
                let
                    form =
                        registrationForm SiteBurundi burundiId
                in
                tapRegistrationSave SiteBurundi (runFetchLoop SiteBurundi form emptyModelIndexedDb) form
                    |> Expect.equal (Warned existingBurundiPerson)
        , test "an ID typed with spaces around it is checked as the ID without them" <|
            -- Burundi saves the ID trimmed, and the search matches the trimmed ID.
            \_ ->
                neededChecks SiteBurundi emptyModelIndexedDb (registrationForm SiteBurundi ("  " ++ burundiId ++ " "))
                    |> Expect.equal [ burundiId ]
        , test "a check stored for the trimmed ID counts for the ID typed with spaces" <|
            \_ ->
                nationalIdCheckPending SiteBurundi
                    (registrationForm SiteBurundi ("  " ++ burundiId ++ " "))
                    (checked burundiId emptyModelIndexedDb)
                    |> Expect.equal False
        ]


nationalIdSyncBeforeSaveTest : Test
nationalIdSyncBeforeSaveTest =
    let
        form =
            registrationForm SiteRwanda rwandaId

        -- The ID was typed and checked, then a person record arrived by sync.
        syncedAfterCheck =
            emptyModelIndexedDb
                |> checked rwandaId
                |> syncArrives
    in
    describe "Registration national ID check: The warning still shows when other person records arrive by sync between typing the ID and tapping Save"
        [ test "The warning still shows when other person records arrive by sync between typing the ID and tapping Save" <|
            -- The fetch loop runs after the sync, then the user taps Save.
            \_ ->
                tapRegistrationSave SiteRwanda (runFetchLoop SiteRwanda form syncedAfterCheck) form
                    |> Expect.equal (Warned existingPerson)
        , test "after the sync, the page asks for the typed ID to be checked again" <|
            \_ ->
                neededChecks SiteRwanda syncedAfterCheck form
                    |> Expect.equal [ rwandaId ]
        , test "after the sync and before the repeated check returns, Save waits" <|
            \_ ->
                nationalIdCheckPending SiteRwanda form syncedAfterCheck
                    |> Expect.equal True
        , test "tapping Save after the sync and before the repeated check returns does not save the person" <|
            \_ ->
                tapRegistrationSave SiteRwanda syncedAfterCheck form
                    |> Expect.equal HeldBack
        , test "a sync while the check is running: the warning still shows once the page has checked again" <|
            -- The search started, the sync emptied the stored searches before
            -- the answer, so the answer has nowhere to land.
            \_ ->
                let
                    syncedWhileLoading =
                        emptyModelIndexedDb
                            |> withSearch rwandaId Loading
                            |> syncArrives
                in
                tapRegistrationSave SiteRwanda (runFetchLoop SiteRwanda form syncedWhileLoading) form
                    |> Expect.equal (Warned existingPerson)
        , test "a site that is not Rwanda: after a sync, the page asks for the free-text ID to be checked again" <|
            \_ ->
                neededChecks SiteBurundi
                    (emptyModelIndexedDb |> checked burundiId |> syncArrives)
                    (registrationForm SiteBurundi burundiId)
                    |> Expect.equal [ burundiId ]
        , test "once the repeated check comes back after the sync, Save is active" <|
            -- Guards the other direction: once the repeated check came back,
            -- Save does not wait any longer.
            \_ ->
                nationalIdCheckPending SiteRwanda form (runFetchLoop SiteRwanda form syncedAfterCheck)
                    |> Expect.equal False
        ]


nationalIdCheckRunningTest : Test
nationalIdCheckRunningTest =
    let
        form =
            registrationForm SiteRwanda rwandaId
    in
    describe "Registration national ID check: While the check for the typed ID is still running, the Save button is disabled. It becomes active when the check finishes."
        [ test "While the check for the typed ID is still running, the Save button is disabled" <|
            \_ ->
                nationalIdCheckPending SiteRwanda form (withSearch rwandaId Loading emptyModelIndexedDb)
                    |> Expect.equal True
        , test "Save is disabled before the check for the typed ID has been sent" <|
            -- Nothing stored for the ID: the "no answer" shape.
            \_ ->
                nationalIdCheckPending SiteRwanda form emptyModelIndexedDb
                    |> Expect.equal True
        , test "Save is disabled when the check is stored as not asked" <|
            \_ ->
                nationalIdCheckPending SiteRwanda form (withSearch rwandaId NotAsked emptyModelIndexedDb)
                    |> Expect.equal True
        , test "tapping Save while the check is running does not save the person" <|
            \_ ->
                tapRegistrationSave SiteRwanda (withSearch rwandaId Loading emptyModelIndexedDb) form
                    |> Expect.equal HeldBack
        , test "while the check is running, the page does not send it a second time" <|
            \_ ->
                neededChecks SiteRwanda (withSearch rwandaId Loading emptyModelIndexedDb) form
                    |> Expect.equal []
        , test "It becomes active when the check finishes with no match" <|
            \_ ->
                nationalIdCheckPending SiteRwanda form (withSearch rwandaId (Success Dict.empty) emptyModelIndexedDb)
                    |> Expect.equal False
        , test "It becomes active when the check finishes with a match" <|
            \_ ->
                nationalIdCheckPending SiteRwanda form (checked rwandaId emptyModelIndexedDb)
                    |> Expect.equal False
        , test "a site that is not Rwanda: Save is disabled while the free-text ID's check is running" <|
            \_ ->
                nationalIdCheckPending SiteBurundi (registrationForm SiteBurundi burundiId) (withSearch burundiId Loading emptyModelIndexedDb)
                    |> Expect.equal True
        ]


nationalIdChangedTest : Test
nationalIdChangedTest =
    let
        -- The first ID was typed and checked, then replaced by another.
        changedForm =
            registrationForm SiteRwanda rwandaId
                |> retype SiteRwanda otherRwandaId

        firstChecked =
            checked rwandaId emptyModelIndexedDb
    in
    describe "Registration national ID check: Changing the ID to a different one disables Save again until the new ID has been checked."
        [ test "Changing the ID to a different one disables Save again" <|
            \_ ->
                nationalIdCheckPending SiteRwanda changedForm firstChecked
                    |> Expect.equal True
        , test "after changing the ID, the page asks for the new ID to be checked, not the old one" <|
            \_ ->
                neededChecks SiteRwanda firstChecked changedForm
                    |> Expect.equal [ otherRwandaId ]
        , test "tapping Save after changing the ID and before the new ID is checked does not save the person" <|
            \_ ->
                tapRegistrationSave SiteRwanda firstChecked changedForm
                    |> Expect.equal HeldBack
        , test "until the new ID has been checked: once it has, Save is active again" <|
            \_ ->
                nationalIdCheckPending SiteRwanda changedForm (checked otherRwandaId firstChecked)
                    |> Expect.equal False
        , test "a changed ID with no match saves, without the warning about the old ID's person" <|
            \_ ->
                tapRegistrationSave SiteRwanda (runFetchLoop SiteRwanda changedForm firstChecked) changedForm
                    |> Expect.equal Posted
        , test "changing the ID to one of an existing person shows the warning for the new ID" <|
            \_ ->
                let
                    form =
                        registrationForm SiteRwanda otherRwandaId
                            |> retype SiteRwanda rwandaId

                    db =
                        withSearch otherRwandaId (Success Dict.empty) emptyModelIndexedDb
                in
                tapRegistrationSave SiteRwanda (runFetchLoop SiteRwanda form db) form
                    |> Expect.equal (Warned existingPerson)
        , test "changing the ID back to one already checked does not disable Save" <|
            \_ ->
                nationalIdCheckPending SiteRwanda
                    (changedForm |> retype SiteRwanda rwandaId)
                    (checked otherRwandaId firstChecked)
                    |> Expect.equal False
        ]


nationalIdCheckFailedTest : Test
nationalIdCheckFailedTest =
    let
        form =
            registrationForm SiteRwanda rwandaId

        failedCheck =
            withSearch rwandaId (Failure Http.NetworkError) emptyModelIndexedDb
    in
    describe "Registration national ID check: If the check fails, Save stays possible, so registration is never blocked."
        [ test "If the check fails, Save stays possible" <|
            \_ ->
                nationalIdCheckPending SiteRwanda form failedCheck
                    |> Expect.equal False
        , test "If the check fails, tapping Save saves the person" <|
            \_ ->
                tapRegistrationSave SiteRwanda failedCheck form
                    |> Expect.equal Posted
        , test "a failed check is not sent again on every pass of the fetch loop" <|
            -- Otherwise Save would flip between disabled and active.
            \_ ->
                neededChecks SiteRwanda failedCheck form
                    |> Expect.equal []
        , test "a site that is not Rwanda: if the check fails, Save stays possible" <|
            \_ ->
                nationalIdCheckPending SiteBurundi
                    (registrationForm SiteBurundi burundiId)
                    (withSearch burundiId (Failure Http.Timeout) emptyModelIndexedDb)
                    |> Expect.equal False
        ]


nationalIdNotCheckableTest : Test
nationalIdNotCheckableTest =
    let
        -- The typed-ID search starts above 13 characters; 13 is the longest
        -- ID too short to check.
        thirteenCharacters =
            "1234567890123"
    in
    describe "Registration national ID check: An ID too short to check, or no ID at all, never disables Save."
        [ test "An ID too short to check never disables Save" <|
            \_ ->
                nationalIdCheckPending SiteRwanda (registrationForm SiteRwanda "12345") emptyModelIndexedDb
                    |> Expect.equal False
        , test "no ID at all never disables Save" <|
            \_ ->
                nationalIdCheckPending SiteRwanda (registrationFormWithoutId SiteRwanda) emptyModelIndexedDb
                    |> Expect.equal False
        , test "an ID that was typed and then cleared never disables Save" <|
            \_ ->
                nationalIdCheckPending SiteRwanda
                    (registrationForm SiteRwanda rwandaId |> retype SiteRwanda "")
                    emptyModelIndexedDb
                    |> Expect.equal False
        , test "an ID of spaces only never disables Save" <|
            \_ ->
                nationalIdCheckPending SiteRwanda (registrationForm SiteRwanda "      ") emptyModelIndexedDb
                    |> Expect.equal False
        , test "an ID of 13 characters never disables Save" <|
            \_ ->
                nationalIdCheckPending SiteRwanda (registrationForm SiteRwanda thirteenCharacters) emptyModelIndexedDb
                    |> Expect.equal False
        , test "an ID shortened below the length checked never disables Save" <|
            \_ ->
                nationalIdCheckPending SiteRwanda
                    (registrationForm SiteRwanda rwandaId |> retype SiteRwanda "11998")
                    emptyModelIndexedDb
                    |> Expect.equal False
        , test "the page asks for no check for an ID too short or no ID" <|
            \_ ->
                [ registrationForm SiteRwanda "12345"
                , registrationForm SiteRwanda thirteenCharacters
                , registrationFormWithoutId SiteRwanda
                , registrationForm SiteRwanda ""
                ]
                    |> List.concatMap (neededChecks SiteRwanda emptyModelIndexedDb)
                    |> Expect.equal []
        , test "a site that is not Rwanda: a short free-text ID nobody has saves once its check has come back" <|
            -- Burundi and Somalia check an ID of any length, so a short ID is
            -- checked too; with no match, Save registers the person.
            \_ ->
                let
                    form =
                        registrationForm SiteBurundi "AB-1"
                in
                tapRegistrationSave SiteBurundi (runFetchLoop SiteBurundi form emptyModelIndexedDb) form
                    |> Expect.equal Posted
        , test "a site that is not Rwanda: no ID at all saves at once" <|
            \_ ->
                tapRegistrationSave SiteBurundi emptyModelIndexedDb (registrationFormWithoutId SiteBurundi)
                    |> Expect.equal Posted
        , test "no ID at all saves at once" <|
            \_ ->
                tapRegistrationSave SiteRwanda emptyModelIndexedDb (registrationFormWithoutId SiteRwanda)
                    |> Expect.equal Posted
        ]


nationalIdNoMatchTest : Test
nationalIdNoMatchTest =
    let
        form =
            registrationForm SiteRwanda otherRwandaId
    in
    describe "Registration national ID check: An ID with no existing match saves with no warning."
        [ test "An ID with no existing match saves with no warning" <|
            \_ ->
                tapRegistrationSave SiteRwanda (runFetchLoop SiteRwanda form emptyModelIndexedDb) form
                    |> Expect.equal Posted
        , test "an ID with no match, after a sync and the repeated check, saves with no warning" <|
            \_ ->
                let
                    db =
                        emptyModelIndexedDb
                            |> checked otherRwandaId
                            |> syncArrives
                in
                tapRegistrationSave SiteRwanda (runFetchLoop SiteRwanda form db) form
                    |> Expect.equal Posted
        , test "a site that is not Rwanda: a free-text ID with no match saves with no warning" <|
            \_ ->
                let
                    burundiForm =
                        registrationForm SiteBurundi "BU-9999999999999"
                in
                tapRegistrationSave SiteBurundi (runFetchLoop SiteBurundi burundiForm emptyModelIndexedDb) burundiForm
                    |> Expect.equal Posted
        ]


editPersonUnchangedTest : Test
editPersonUnchangedTest =
    describe "Registration national ID check: Editing an existing person is unchanged."
        [ test "Editing an existing person saves with no check stored for the ID" <|
            \_ ->
                tapSave (EditPerson editedPersonId) SiteRwanda emptyModelIndexedDb (editForm rwandaId)
                    |> Expect.equal Patched
        , test "editing an existing person saves while a check for the ID is running" <|
            \_ ->
                tapSave (EditPerson editedPersonId)
                    SiteRwanda
                    (withSearch rwandaId Loading emptyModelIndexedDb)
                    (editForm rwandaId)
                    |> Expect.equal Patched
        , test "editing an existing person shows no duplicate warning when the ID matches someone" <|
            \_ ->
                tapSave (EditPerson editedPersonId) SiteRwanda (checked rwandaId emptyModelIndexedDb) (editForm rwandaId)
                    |> Expect.equal Patched
        ]



-- NATIONAL ID WARNING NAMES ONLY A PERSON WITH THE SAME ID
--
-- The device search behind the warning returns every person whose ID starts
-- with the typed ID, ignoring upper and lower case. On Burundi and Somalia,
-- which accept any text as the ID, that can return people whose ID is longer
-- than the typed one. Only a person whose ID is the same as the typed ID
-- (ignoring case, and ignoring spaces typed around it) is a duplicate.
--
-- Each scenario below builds a population of existing people, runs the
-- simulated device search for the trimmed typed ID, and taps Save. The order in
-- which the search lists its results is not something the warning may depend
-- on, so most scenarios run Save twice: with the results in the population's
-- order and in the reverse order, and expect the same outcome both times.
--
-- All IDs are longer than 13 characters, so the page does check them.


{-| The ID typed on Burundi's registration form: 16 characters of free text.
-}
typedBurundiId : String
typedBurundiId =
    burundiId


{-| The ID typed on Somalia's registration form.
-}
typedSomaliaId : String
typedSomaliaId =
    "SO-ABC1234567890"


existingWith : String -> String -> ( PersonId, Person )
existingWith key nationalId =
    ( toEntityUuid key
    , { testPerson | name = "Holder of " ++ nationalId, firstName = "Holder", secondName = key, nationalIdNumber = Just nationalId }
    )


{-| Someone whose ID is the typed ID with a character more: "BU-0001234567890"
is typed, this person has "BU-00012345678901".
-}
startsWithTyped : String -> ( PersonId, Person )
startsWithTyped typed =
    existingWith "starts-with-typed" (typed ++ "1")


{-| A second person whose ID starts with the typed ID, with a suffix of letters.
-}
alsoStartsWithTyped : String -> ( PersonId, Person )
alsoStartsWithTyped typed =
    existingWith "also-starts-with-typed" (typed ++ "-B")


{-| The person who really has the typed ID.
-}
sameAsTyped : String -> ( PersonId, Person )
sameAsTyped typed =
    existingWith "same-as-typed" typed


{-| The search for the trimmed typed ID has come back from the device, with
the matches listed in the order of `people`.
-}
searchedAmong : List ( PersonId, Person ) -> String -> ModelIndexedDb -> ModelIndexedDb
searchedAmong people nationalId =
    withSearch nationalId (Success (Dict.fromList (deviceSearch people nationalId)))


{-| One pass of the fetch loop against a given population: every search the
page asks for is run on the device and comes back.
-}
runFetchLoopAmong : Site -> List ( PersonId, Person ) -> PersonForm -> ModelIndexedDb -> ModelIndexedDb
runFetchLoopAmong site people form db =
    neededChecks site db form
        |> List.foldl (searchedAmong people) db


{-| Types the ID on a fresh registration form, lets the page's search run
against `people`, and taps Save; twice, with the search results in the
population's order and in reverse order.
-}
saveAmong : Site -> List ( PersonId, Person ) -> String -> List SaveOutcome
saveAmong site people typed =
    let
        form =
            registrationForm site typed
    in
    [ people, List.reverse people ]
        |> List.map
            (\ordered ->
                tapRegistrationSave site (runFetchLoopAmong site ordered form emptyModelIndexedDb) form
            )


{-| The same outcome for both orders of the search results.
-}
expectBothOrders : SaveOutcome -> List SaveOutcome -> Expectation
expectBothOrders outcome =
    Expect.equal [ outcome, outcome ]


nationalIdSameIdOnlyTest : Test
nationalIdSameIdOnlyTest =
    let
        criterion =
            "On a site that accepts any text as the ID, the warning on Save appears only when an existing person's ID is the same as the typed ID"
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- Burundi. Two people have IDs that start with the typed ID; nobody
            -- has the typed ID itself. Save registers the new person.
            \_ ->
                saveAmong SiteBurundi
                    [ startsWithTyped typedBurundiId, alsoStartsWithTyped typedBurundiId ]
                    typedBurundiId
                    |> expectBothOrders Posted
        , test (criterion ++ ": Somalia") <|
            \_ ->
                saveAmong SiteSomalia
                    [ startsWithTyped typedSomaliaId, alsoStartsWithTyped typedSomaliaId ]
                    typedSomaliaId
                    |> expectBothOrders Posted
        , test "Burundi: a person with the same ID still triggers the warning, naming that person" <|
            \_ ->
                saveAmong SiteBurundi [ sameAsTyped typedBurundiId ] typedBurundiId
                    |> expectBothOrders (Warned (Tuple.second (sameAsTyped typedBurundiId)))
        , test "Somalia: a person with the same ID still triggers the warning, naming that person" <|
            \_ ->
                saveAmong SiteSomalia [ sameAsTyped typedSomaliaId ] typedSomaliaId
                    |> expectBothOrders (Warned (Tuple.second (sameAsTyped typedSomaliaId)))
        , test "Burundi: a person whose ID the typed ID starts with (a shorter ID) does not trigger the warning" <|
            -- The device search would not return them; checked so a fix that
            -- compares in the wrong direction is caught too.
            \_ ->
                saveAmong SiteBurundi [ existingWith "shorter" (String.dropRight 1 typedBurundiId) ] typedBurundiId
                    |> expectBothOrders Posted
        , test "Burundi: the Somalia and Burundi fixture forms are complete" <|
            \_ ->
                Expect.all
                    [ \_ -> expectValid (registrationForm SiteBurundi typedBurundiId)
                    , \_ -> expectValid (registrationForm SiteSomalia typedSomaliaId)
                    ]
                    ()
        ]


nationalIdStartsWithOnlyTest : Test
nationalIdStartsWithOnlyTest =
    let
        criterion =
            "A person whose ID only starts with the typed ID does not trigger the warning, and the new person is saved without it"
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- The issue's own example, at a length the page checks: typing
            -- "BU-0001234567890" while "BU-00012345678901" is registered.
            \_ ->
                saveAmong SiteBurundi [ startsWithTyped typedBurundiId ] typedBurundiId
                    |> expectBothOrders Posted
        , test (criterion ++ ": Somalia") <|
            \_ ->
                saveAmong SiteSomalia [ startsWithTyped typedSomaliaId ] typedSomaliaId
                    |> expectBothOrders Posted
        , test "the search for the typed ID does return that person, so Save has a result to read" <|
            -- Guards the scenario itself: the stored result is not empty.
            \_ ->
                let
                    form =
                        registrationForm SiteBurundi typedBurundiId
                in
                runFetchLoopAmong SiteBurundi [ startsWithTyped typedBurundiId ] form emptyModelIndexedDb
                    |> .personSearchesByNationalId
                    |> Dict.get typedBurundiId
                    |> Maybe.andThen RemoteData.toMaybe
                    |> Maybe.map Dict.size
                    |> Expect.equal (Just 1)
        , test "a person whose ID starts with the typed ID in another case does not trigger the warning" <|
            -- "bu-00012345678901" is found by the case-blind search, and is
            -- still not the same ID as "BU-0001234567890".
            \_ ->
                saveAmong SiteBurundi
                    [ existingWith "starts-with-lower" (String.toLower typedBurundiId ++ "1") ]
                    typedBurundiId
                    |> expectBothOrders Posted
        , test "a person whose ID only starts with the typed ID, and the search arrives after a sync, still saves without the warning" <|
            -- The first search came back, a person record arrived by sync and
            -- emptied it, and the page searched again before Save.
            \_ ->
                let
                    people =
                        [ startsWithTyped typedBurundiId ]

                    form =
                        registrationForm SiteBurundi typedBurundiId

                    db =
                        emptyModelIndexedDb
                            |> runFetchLoopAmong SiteBurundi people form
                            |> syncArrives
                            |> runFetchLoopAmong SiteBurundi people form
                in
                tapRegistrationSave SiteBurundi db form
                    |> Expect.equal Posted
        ]


nationalIdSeveralResultsTest : Test
nationalIdSeveralResultsTest =
    let
        criterion =
            "When several people's IDs start with the typed ID and one is the same, the warning names that one"

        burundiPeople =
            [ startsWithTyped typedBurundiId, sameAsTyped typedBurundiId, alsoStartsWithTyped typedBurundiId ]

        burundiSame =
            Tuple.second (sameAsTyped typedBurundiId)
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- The same person sits between two whose IDs only start with the
            -- typed one; whichever order the search lists them in, the warning
            -- names the person with the same ID.
            \_ ->
                saveAmong SiteBurundi burundiPeople typedBurundiId
                    |> expectBothOrders (Warned burundiSame)
        , test (criterion ++ ": the search lists the same person first") <|
            -- One order only, stored as listed.
            \_ ->
                tapRegistrationSave SiteBurundi
                    (searchedAmong
                        [ sameAsTyped typedBurundiId, startsWithTyped typedBurundiId, alsoStartsWithTyped typedBurundiId ]
                        typedBurundiId
                        emptyModelIndexedDb
                    )
                    (registrationForm SiteBurundi typedBurundiId)
                    |> Expect.equal (Warned burundiSame)
        , test (criterion ++ ": the search lists the same person last") <|
            \_ ->
                tapRegistrationSave SiteBurundi
                    (searchedAmong
                        [ startsWithTyped typedBurundiId, alsoStartsWithTyped typedBurundiId, sameAsTyped typedBurundiId ]
                        typedBurundiId
                        emptyModelIndexedDb
                    )
                    (registrationForm SiteBurundi typedBurundiId)
                    |> Expect.equal (Warned burundiSame)
        , test (criterion ++ ": Somalia") <|
            \_ ->
                saveAmong SiteSomalia
                    [ startsWithTyped typedSomaliaId, sameAsTyped typedSomaliaId, alsoStartsWithTyped typedSomaliaId ]
                    typedSomaliaId
                    |> expectBothOrders (Warned (Tuple.second (sameAsTyped typedSomaliaId)))
        , test (criterion ++ ": the stored search result for the typed ID") <|
            -- Same scenario, with the result stored directly rather than
            -- through the fetch loop.
            \_ ->
                [ burundiPeople, List.reverse burundiPeople ]
                    |> List.map
                        (\people ->
                            tapRegistrationSave SiteBurundi
                                (searchedAmong people typedBurundiId emptyModelIndexedDb)
                                (registrationForm SiteBurundi typedBurundiId)
                        )
                    |> expectBothOrders (Warned burundiSame)
        ]


nationalIdCaseTest : Test
nationalIdCaseTest =
    let
        criterion =
            "IDs that differ only in upper or lower case count as the same"

        lowerTyped =
            String.toLower typedBurundiId

        upperHolder =
            existingWith "upper-case-holder" typedBurundiId

        lowerHolder =
            existingWith "lower-case-holder" lowerTyped
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- Typed in lower case, registered in upper case.
            \_ ->
                saveAmong SiteBurundi [ upperHolder ] lowerTyped
                    |> expectBothOrders (Warned (Tuple.second upperHolder))
        , test (criterion ++ ": typed in upper case, registered in lower case") <|
            \_ ->
                saveAmong SiteBurundi [ lowerHolder ] typedBurundiId
                    |> expectBothOrders (Warned (Tuple.second lowerHolder))
        , test (criterion ++ ": among people whose IDs only start with the typed ID, the one differing only in case is named") <|
            \_ ->
                saveAmong SiteBurundi
                    [ startsWithTyped typedBurundiId, upperHolder, alsoStartsWithTyped typedBurundiId ]
                    lowerTyped
                    |> expectBothOrders (Warned (Tuple.second upperHolder))
        , test (criterion ++ ": mixed case on both sides, Somalia") <|
            \_ ->
                let
                    holder =
                        existingWith "mixed-case-holder" "So-aBc1234567890"
                in
                saveAmong SiteSomalia
                    [ startsWithTyped typedSomaliaId, holder ]
                    "sO-AbC1234567890"
                    |> expectBothOrders (Warned (Tuple.second holder))
        ]


nationalIdSpacesTest : Test
nationalIdSpacesTest =
    let
        criterion =
            "Spaces before or after the ID are ignored, as today"

        typedWithSpaces =
            "  " ++ typedBurundiId ++ " "
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- The ID typed with spaces around it still finds the person with
            -- the same ID, and the warning names them.
            \_ ->
                saveAmong SiteBurundi [ sameAsTyped typedBurundiId ] typedWithSpaces
                    |> expectBothOrders (Warned (Tuple.second (sameAsTyped typedBurundiId)))
        , test (criterion ++ ": with spaces typed, a person whose ID only starts with the ID does not trigger the warning") <|
            \_ ->
                saveAmong SiteBurundi [ startsWithTyped typedBurundiId ] typedWithSpaces
                    |> expectBothOrders Posted
        , test (criterion ++ ": with spaces typed and several results, the warning names the person with the same ID") <|
            \_ ->
                saveAmong SiteBurundi
                    [ startsWithTyped typedBurundiId, sameAsTyped typedBurundiId, alsoStartsWithTyped typedBurundiId ]
                    typedWithSpaces
                    |> expectBothOrders (Warned (Tuple.second (sameAsTyped typedBurundiId)))
        , test (criterion ++ ": with spaces typed in lower case, the person with the ID in upper case is named") <|
            \_ ->
                saveAmong SiteBurundi
                    [ startsWithTyped typedBurundiId, sameAsTyped typedBurundiId ]
                    ("  " ++ String.toLower typedBurundiId ++ " ")
                    |> expectBothOrders (Warned (Tuple.second (sameAsTyped typedBurundiId)))
        , test (criterion ++ ": Rwanda") <|
            \_ ->
                saveAmong SiteRwanda [ ( existingPersonId, existingPerson ) ] (" " ++ rwandaId ++ "  ")
                    |> expectBothOrders (Warned existingPerson)
        ]


nationalIdRwandaUnchangedTest : Test
nationalIdRwandaUnchangedTest =
    let
        criterion =
            "Rwanda's 16-digit IDs behave as before"

        otherRwandan =
            existingWith "other-rwandan" otherRwandaId
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- A 16-digit ID that an existing person has: the warning names them.
            \_ ->
                saveAmong SiteRwanda [ ( existingPersonId, existingPerson ), otherRwandan ] rwandaId
                    |> expectBothOrders (Warned existingPerson)
        , test (criterion ++ ": a 16-digit ID nobody has saves without the warning") <|
            \_ ->
                saveAmong SiteRwanda [ ( existingPersonId, existingPerson ) ] otherRwandaId
                    |> expectBothOrders Posted
        , test (criterion ++ ": with no people registered, the ID saves without the warning") <|
            \_ ->
                saveAmong SiteRwanda [] rwandaId
                    |> expectBothOrders Posted
        , test (criterion ++ ": the page asks for the 16-digit ID to be checked") <|
            \_ ->
                neededChecks SiteRwanda emptyModelIndexedDb (registrationForm SiteRwanda rwandaId)
                    |> Expect.equal [ rwandaId ]
        , test (criterion ++ ": Save still waits while the check is running") <|
            \_ ->
                tapRegistrationSave SiteRwanda
                    (withSearch rwandaId Loading emptyModelIndexedDb)
                    (registrationForm SiteRwanda rwandaId)
                    |> Expect.equal HeldBack
        ]



-- NATIONAL ID CHECK ON BURUNDI AND SOMALIA, WHATEVER THE ID'S LENGTH
--
-- Burundi and Somalia accept any text as the national ID, so an existing
-- person may hold a short one such as "BU-12345". Registering a new person
-- with that same ID must show the duplicate warning, just as a long ID does.
-- Rwanda's IDs are 16 digits and keep the check they have today.
--
-- The scenarios reuse the harness above: `saveAmong` types the ID on a fresh
-- registration form, lets every search the page asks for run on the simulated
-- device search (IDs that START WITH the typed text, case-blind), and taps
-- Save, once per order of the search results.


{-| A short free-text ID on Burundi, the issue's example.
-}
shortBurundiId : String
shortBurundiId =
    "BU-12345"


{-| A short free-text ID on Somalia.
-}
shortSomaliaId : String
shortSomaliaId =
    "SO-777"


{-| A Burundi ID of exactly 13 characters: the longest one the length rule
meant for Rwanda's IDs leaves out.
-}
thirteenCharacterBurundiId : String
thirteenCharacterBurundiId =
    "BU-1234567890"


holderOf : String -> String -> Person
holderOf key nationalId =
    Tuple.second (existingWith key nationalId)


nationalIdAnyLengthTest : Test
nationalIdAnyLengthTest =
    let
        criterion =
            "On Burundi and Somalia, registering a person with the same national ID as an existing person shows the duplicate warning, whatever the ID's length"
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test (criterion ++ " (e.g. \"BU-12345\")") <|
            -- Burundi. Someone already holds "BU-12345"; the new person is
            -- registered with "BU-12345" and Save shows the warning naming them.
            \_ ->
                saveAmong SiteBurundi [ existingWith "short-id-holder" shortBurundiId ] shortBurundiId
                    |> expectBothOrders (Warned (holderOf "short-id-holder" shortBurundiId))
        , test (criterion ++ ": Somalia") <|
            \_ ->
                saveAmong SiteSomalia [ existingWith "short-id-holder" shortSomaliaId ] shortSomaliaId
                    |> expectBothOrders (Warned (holderOf "short-id-holder" shortSomaliaId))
        , test (criterion ++ ": an ID of 13 characters") <|
            -- The longest ID the old length rule left unchecked.
            \_ ->
                saveAmong SiteBurundi [ existingWith "thirteen" thirteenCharacterBurundiId ] thirteenCharacterBurundiId
                    |> expectBothOrders (Warned (holderOf "thirteen" thirteenCharacterBurundiId))
        , test (criterion ++ ": an ID of one character") <|
            \_ ->
                saveAmong SiteBurundi [ existingWith "one-character" "7" ] "7"
                    |> expectBothOrders (Warned (holderOf "one-character" "7"))
        , test (criterion ++ ": an ID of 14 characters, as before") <|
            -- Guards the long side of the old length rule.
            \_ ->
                saveAmong SiteBurundi [ existingWith "fourteen" "BU-12345678901" ] "BU-12345678901"
                    |> expectBothOrders (Warned (holderOf "fourteen" "BU-12345678901"))
        , test (criterion ++ ": the page asks for the short ID to be checked") <|
            \_ ->
                neededChecks SiteBurundi emptyModelIndexedDb (registrationForm SiteBurundi shortBurundiId)
                    |> Expect.equal [ shortBurundiId ]
        , test (criterion ++ ": Somalia, the page asks for the short ID to be checked") <|
            \_ ->
                neededChecks SiteSomalia emptyModelIndexedDb (registrationForm SiteSomalia shortSomaliaId)
                    |> Expect.equal [ shortSomaliaId ]
        , test (criterion ++ ": after a sync empties the stored check, the short ID is checked again and still warns") <|
            -- The short ID was checked, a person record arrived by sync and
            -- emptied the stored check, the fetch loop ran, then Save.
            \_ ->
                let
                    people =
                        [ existingWith "short-id-holder" shortBurundiId ]

                    form =
                        registrationForm SiteBurundi shortBurundiId

                    db =
                        emptyModelIndexedDb
                            |> searchedAmong people shortBurundiId
                            |> syncArrives
                            |> runFetchLoopAmong SiteBurundi people form
                in
                tapRegistrationSave SiteBurundi db form
                    |> Expect.equal (Warned (holderOf "short-id-holder" shortBurundiId))
        , test (criterion ++ ": a short ID nobody has saves without the warning") <|
            \_ ->
                saveAmong SiteBurundi [ existingWith "other" "BU-99999" ] shortBurundiId
                    |> expectBothOrders Posted
        , test (criterion ++ ": the short-ID fixture forms are complete") <|
            \_ ->
                Expect.all
                    [ \_ -> expectValid (registrationForm SiteBurundi shortBurundiId)
                    , \_ -> expectValid (registrationForm SiteSomalia shortSomaliaId)
                    , \_ -> expectValid (registrationForm SiteBurundi thirteenCharacterBurundiId)
                    , \_ -> expectValid (registrationForm SiteBurundi "7")
                    ]
                    ()
        ]


nationalIdAnyLengthCaseAndSpacesTest : Test
nationalIdAnyLengthCaseAndSpacesTest =
    let
        criterion =
            "Case and spaces around the ID are ignored, as today"

        holder =
            existingWith "short-id-holder" shortBurundiId
    in
    describe ("Registration national ID check (short IDs): " ++ criterion)
        [ test (criterion ++ ": a short ID typed in lower case with spaces around it warns about the holder") <|
            -- "  bu-12345 " is typed; "BU-12345" is registered.
            \_ ->
                saveAmong SiteBurundi [ holder ] ("  " ++ String.toLower shortBurundiId ++ " ")
                    |> expectBothOrders (Warned (Tuple.second holder))
        , test (criterion ++ ": typed in upper case, registered in lower case") <|
            \_ ->
                saveAmong SiteBurundi [ existingWith "lower-holder" (String.toLower shortBurundiId) ] shortBurundiId
                    |> expectBothOrders (Warned (holderOf "lower-holder" (String.toLower shortBurundiId)))
        , test (criterion ++ ": Somalia, spaces and mixed case") <|
            \_ ->
                saveAmong SiteSomalia [ existingWith "somali-holder" shortSomaliaId ] " so-777  "
                    |> expectBothOrders (Warned (holderOf "somali-holder" shortSomaliaId))
        , test (criterion ++ ": the page checks the short ID without the spaces") <|
            \_ ->
                neededChecks SiteBurundi emptyModelIndexedDb (registrationForm SiteBurundi ("  " ++ shortBurundiId ++ " "))
                    |> Expect.equal [ shortBurundiId ]
        , test (criterion ++ ": a check stored for the trimmed short ID counts for the ID typed with spaces") <|
            \_ ->
                nationalIdCheckPending SiteBurundi
                    (registrationForm SiteBurundi ("  " ++ shortBurundiId ++ " "))
                    (searchedAmong [ holder ] shortBurundiId emptyModelIndexedDb)
                    |> Expect.equal False
        ]


nationalIdAnyLengthStartsWithOnlyTest : Test
nationalIdAnyLengthStartsWithOnlyTest =
    let
        criterion =
            "An ID that only starts with an existing one (\"BU-123\" when \"BU-12345\" exists) shows no warning"

        people =
            [ existingWith "longer-id-holder" shortBurundiId ]
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- "BU-123" is typed; the search finds "BU-12345", which is not the
            -- same ID, so Save registers the new person.
            \_ ->
                saveAmong SiteBurundi people "BU-123"
                    |> expectBothOrders Posted
        , test (criterion ++ ": the search for \"BU-123\" is made and does return the holder of \"BU-12345\"") <|
            -- Guards the scenario: Save has a non-empty result to read, so the
            -- test above is about the comparison, not about a missing check.
            \_ ->
                let
                    form =
                        registrationForm SiteBurundi "BU-123"
                in
                runFetchLoopAmong SiteBurundi people form emptyModelIndexedDb
                    |> .personSearchesByNationalId
                    |> Dict.get "BU-123"
                    |> Maybe.andThen RemoteData.toMaybe
                    |> Maybe.map Dict.size
                    |> Expect.equal (Just 1)
        , test (criterion ++ ": in another case") <|
            \_ ->
                saveAmong SiteBurundi [ existingWith "lower-longer" (String.toLower shortBurundiId) ] "BU-123"
                    |> expectBothOrders Posted
        , test (criterion ++ ": Somalia") <|
            \_ ->
                saveAmong SiteSomalia [ existingWith "longer-somali" shortSomaliaId ] "SO-7"
                    |> expectBothOrders Posted
        , test (criterion ++ ": among several longer IDs, the one holding the typed ID is named") <|
            \_ ->
                saveAmong SiteBurundi
                    [ existingWith "longer-id-holder" shortBurundiId
                    , existingWith "same-short" "BU-123"
                    , existingWith "longer-letters" "BU-123-B"
                    ]
                    "BU-123"
                    |> expectBothOrders (Warned (holderOf "same-short" "BU-123"))
        ]


nationalIdAnyLengthManyResultsTest : Test
nationalIdAnyLengthManyResultsTest =
    let
        criterion =
            "The warning still shows when many existing IDs start with the typed ID"

        -- 600 people hold "BU-10", "BU-11" ... "BU-1599", every one starting with
        -- "BU-1"; one more person holds "BU-1" itself, listed last.
        startingWithTyped =
            List.range 0 599
                |> List.map (\n -> existingWith ("starts-with-" ++ String.fromInt n) ("BU-1" ++ String.fromInt n))

        sameHolder =
            existingWith "same-as-typed" "BU-1"
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- The simulated device search returns all 601 people; whatever
            -- their order, the warning names the holder of "BU-1".
            \_ ->
                saveAmong SiteBurundi (startingWithTyped ++ [ sameHolder ]) "BU-1"
                    |> expectBothOrders (Warned (Tuple.second sameHolder))
        , test (criterion ++ ": Somalia") <|
            \_ ->
                let
                    somaliPeople =
                        List.range 0 599
                            |> List.map (\n -> existingWith ("so-starts-with-" ++ String.fromInt n) ("SO-7" ++ String.fromInt n))

                    somaliHolder =
                        existingWith "so-same-as-typed" "SO-7"
                in
                saveAmong SiteSomalia (somaliHolder :: somaliPeople) "SO-7"
                    |> expectBothOrders (Warned (Tuple.second somaliHolder))
        , test (criterion ++ ": when none of them holds the typed ID, Save registers the person") <|
            \_ ->
                saveAmong SiteBurundi startingWithTyped "BU-1"
                    |> expectBothOrders Posted
        ]


nationalIdAnyLengthSaveWaitsTest : Test
nationalIdAnyLengthSaveWaitsTest =
    let
        criterion =
            "Save waits for the check, as today"

        form =
            registrationForm SiteBurundi shortBurundiId
    in
    describe ("Registration national ID check (short IDs): " ++ criterion)
        [ test (criterion ++ ": tapping Save while the short ID's check is running does not save the person") <|
            \_ ->
                tapRegistrationSave SiteBurundi (withSearch shortBurundiId Loading emptyModelIndexedDb) form
                    |> Expect.equal HeldBack
        , test (criterion ++ ": Save is disabled while the short ID's check is running") <|
            \_ ->
                nationalIdCheckPending SiteBurundi form (withSearch shortBurundiId Loading emptyModelIndexedDb)
                    |> Expect.equal True
        , test (criterion ++ ": Save is disabled before the short ID's check has been sent") <|
            -- Nothing stored for the ID: the "no answer" shape.
            \_ ->
                nationalIdCheckPending SiteBurundi form emptyModelIndexedDb
                    |> Expect.equal True
        , test (criterion ++ ": tapping Save before the short ID's check has been sent does not save the person") <|
            \_ ->
                tapRegistrationSave SiteBurundi emptyModelIndexedDb form
                    |> Expect.equal HeldBack
        , test (criterion ++ ": Save is disabled when the short ID's check is stored as not asked") <|
            \_ ->
                nationalIdCheckPending SiteBurundi form (withSearch shortBurundiId NotAsked emptyModelIndexedDb)
                    |> Expect.equal True
        , test (criterion ++ ": Somalia, tapping Save while the short ID's check is running does not save the person") <|
            \_ ->
                tapRegistrationSave SiteSomalia
                    (withSearch shortSomaliaId Loading emptyModelIndexedDb)
                    (registrationForm SiteSomalia shortSomaliaId)
                    |> Expect.equal HeldBack
        , test (criterion ++ ": after a sync empties the stored check, Save waits for the repeated check") <|
            \_ ->
                nationalIdCheckPending SiteBurundi
                    form
                    (emptyModelIndexedDb |> withSearch shortBurundiId (Success Dict.empty) |> syncArrives)
                    |> Expect.equal True
        , test (criterion ++ ": changing one short ID to another disables Save until the new one is checked") <|
            \_ ->
                nationalIdCheckPending SiteBurundi
                    (form |> retype SiteBurundi "BU-54321")
                    (withSearch shortBurundiId (Success Dict.empty) emptyModelIndexedDb)
                    |> Expect.equal True
        , test (criterion ++ ": while the short ID's check is running, the page does not send it a second time") <|
            \_ ->
                neededChecks SiteBurundi (withSearch shortBurundiId Loading emptyModelIndexedDb) form
                    |> Expect.equal []
        , test (criterion ++ ": once the short ID's check finds nobody, Save is active") <|
            \_ ->
                nationalIdCheckPending SiteBurundi form (withSearch shortBurundiId (Success Dict.empty) emptyModelIndexedDb)
                    |> Expect.equal False
        , test (criterion ++ ": if the short ID's check fails, Save stays possible and saves the person") <|
            \_ ->
                let
                    failedCheck =
                        withSearch shortBurundiId (Failure Http.NetworkError) emptyModelIndexedDb
                in
                Expect.all
                    [ \_ -> nationalIdCheckPending SiteBurundi form failedCheck |> Expect.equal False
                    , \_ -> tapRegistrationSave SiteBurundi failedCheck form |> Expect.equal Posted
                    ]
                    ()
        ]


nationalIdEmptyNotCheckedTest : Test
nationalIdEmptyNotCheckedTest =
    let
        criterion =
            "An empty ID is not checked and shows no warning"

        -- Someone stored with an empty ID, and someone with a short one: an
        -- empty search text would start every ID.
        people =
            [ existingWith "empty-id-holder" ""
            , existingWith "short-id-holder" shortBurundiId
            ]

        emptyForms site =
            [ registrationForm site ""
            , registrationForm site "    "
            , registrationFormWithoutId site
            , registrationForm site shortBurundiId |> retype site ""
            ]
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- Burundi: an empty ID saves at once, with no warning.
            \_ ->
                saveAmong SiteBurundi people ""
                    |> expectBothOrders Posted
        , test (criterion ++ ": the page asks for no check, on Burundi and Somalia") <|
            \_ ->
                (emptyForms SiteBurundi |> List.concatMap (neededChecks SiteBurundi emptyModelIndexedDb))
                    ++ (emptyForms SiteSomalia |> List.concatMap (neededChecks SiteSomalia emptyModelIndexedDb))
                    |> Expect.equal []
        , test (criterion ++ ": Save is never held back, on Burundi and Somalia") <|
            \_ ->
                (emptyForms SiteBurundi |> List.map (\form -> nationalIdCheckPending SiteBurundi form emptyModelIndexedDb))
                    ++ (emptyForms SiteSomalia |> List.map (\form -> nationalIdCheckPending SiteSomalia form emptyModelIndexedDb))
                    |> List.member True
                    |> Expect.equal False
        , test (criterion ++ ": an ID of spaces only saves at once on Somalia") <|
            \_ ->
                saveAmong SiteSomalia people "    "
                    |> expectBothOrders Posted
        , test (criterion ++ ": an ID typed and then cleared saves at once, without the warning for the typed ID") <|
            \_ ->
                let
                    form =
                        registrationForm SiteBurundi shortBurundiId |> retype SiteBurundi ""
                in
                tapRegistrationSave SiteBurundi (searchedAmong people shortBurundiId emptyModelIndexedDb) form
                    |> Expect.equal Posted
        ]


nationalIdRwandaLengthUnchangedTest : Test
nationalIdRwandaLengthUnchangedTest =
    let
        criterion =
            "Rwanda does not change"

        thirteenDigits =
            "1234567890123"

        fourteenDigits =
            "12345678901234"
    in
    describe ("Registration national ID check: " ++ criterion)
        [ test criterion <|
            -- Rwanda's IDs are 16 digits; an ID of 13 characters or fewer is
            -- not checked and does not hold Save, as before.
            \_ ->
                [ "12345", thirteenDigits ]
                    |> List.map (registrationForm SiteRwanda)
                    |> Expect.all
                        [ List.concatMap (neededChecks SiteRwanda emptyModelIndexedDb) >> Expect.equal []
                        , List.map (\form -> nationalIdCheckPending SiteRwanda form emptyModelIndexedDb) >> Expect.equal [ False, False ]
                        ]
        , test (criterion ++ ": an ID of 14 characters is checked, as before") <|
            \_ ->
                neededChecks SiteRwanda emptyModelIndexedDb (registrationForm SiteRwanda fourteenDigits)
                    |> Expect.equal [ fourteenDigits ]
        , test (criterion ++ ": a 16-digit ID of an existing person warns, as before") <|
            \_ ->
                saveAmong SiteRwanda [ ( existingPersonId, existingPerson ) ] rwandaId
                    |> expectBothOrders (Warned existingPerson)
        , test (criterion ++ ": Save waits while a 16-digit ID's check is running, as before") <|
            \_ ->
                nationalIdCheckPending SiteRwanda (registrationForm SiteRwanda rwandaId) (withSearch rwandaId Loading emptyModelIndexedDb)
                    |> Expect.equal True
        ]
