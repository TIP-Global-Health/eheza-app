module Backend.Utils.Test exposing (all)

import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (..)
import Backend.Fetch exposing (shouldFetch)
import Backend.Measurement.Model exposing (AdministrationNote(..), AhezaMother, ChildScoreboardBCGImmunisation, DangerSign(..), DangerSigns, DangerSignsValue, FamilyNutritionMuacChild, FamilyNutritionMuacMother, FamilyPlanningSign(..), FollowUpMeasurements, HIVHealthEducation, HIVHealthEducationSign(..), HIVHealthEducationValue, HeightInCm(..), ImageUrl(..), MalariaTesting, Measurement, MuacInCm(..), NCDFamilyPlanning, NCDFamilyPlanningValue, NutritionFeeding, NutritionFeedingSign(..), NutritionFeedingValue, NutritionFollowUp, NutritionHeight, NutritionSupplementType(..), RapidTestResult(..), StockUpdate, StockUpdateType(..), TuberculosisDOT, TuberculosisDOTSign(..), TuberculosisDOTValue, VaccinationValue, VaccineDose(..), VillageStockManagementMeasurements, WellChildMuac)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.NCDEncounter.Decoder exposing (decodeNCDEncounter)
import Backend.NCDEncounter.Types exposing (NCDDiagnosis(..))
import Backend.Person.Model exposing (Person)
import Backend.Person.Utils exposing (isPersonAnAdult)
import Backend.PrenatalEncounter.Decoder exposing (decodePrenatalEncounter)
import Backend.PrenatalEncounter.Types exposing (PrenatalDiagnosis(..))
import Backend.StockUpdate.Utils exposing (resolveVillageStockManagementData)
import Backend.Utils exposing (clearFinishedPost, isPostInFlight, mapFollowUpMeasurements, resolveMeasurementSlot, storedDiagnosesEqual, updatePersonCaches, updateVillageStockManagementCaches)
import Backend.Village.Model exposing (Village)
import Backend.Village.Utils exposing (resolveVillageResidents)
import Date
import EverySet
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate)
import Http
import Json.Decode exposing (decodeString)
import Pages.EducationSession.Fetch
import Pages.GlobalCaseManagement.Fetch
import Pages.GlobalCaseManagement.Utils exposing (filterFollowUpsOfResidents)
import Pages.StockManagement.Fetch
import Pages.StockManagement.Model exposing (StockManagementContext(..))
import RemoteData exposing (RemoteData(..), WebData)
import Restful.Endpoint exposing (EntityUuid, fromEntityUuid, toEntityUuid)
import Test exposing (Test, describe, test)
import TestFixtures exposing (testChild, testPerson)
import Time


all : Test
all =
    describe "Backend.Utils"
        [ isPostInFlightTests
        , clearFinishedPostTests
        , resolveMeasurementSlotTests
        , storedDiagnosesEqualTests
        , updatePersonCachesTests
        ]


clearFinishedPostTests : Test
clearFinishedPostTests =
    describe "clearFinishedPost"
        [ test "a failed create is forgotten" <|
            \_ ->
                Dict.fromList [ ( "adult", Failure Http.NetworkError ) ]
                    |> clearFinishedPost "adult"
                    |> Expect.equal Dict.empty
        , test "a successful create is forgotten" <|
            \_ ->
                Dict.fromList [ ( "adult", Success () ) ]
                    |> clearFinishedPost "adult"
                    |> Expect.equal Dict.empty
        , test "a create still on its way is kept" <|
            \_ ->
                let
                    dict : Dict String (WebData ())
                    dict =
                        Dict.fromList [ ( "adult", Loading ) ]
                in
                clearFinishedPost "adult" dict
                    |> Expect.equal dict
        , test "other keys are left alone" <|
            \_ ->
                let
                    dict : Dict String (WebData ())
                    dict =
                        Dict.fromList [ ( "other", Failure Http.NetworkError ) ]
                in
                clearFinishedPost "adult" dict
                    |> Expect.equal dict
        ]


{-| Entities are created optimistically: the slot goes `Loading`, we POST, and
the page only moves on once the response lands. The button that started the
create stays live for that whole round-trip, so a second tap would create a
second entity - a duplicate encounter, or worse, a duplicate patient.

`isPostInFlight` is what every create handler in Backend.Update asks before it
posts. These pin the answers that matter: block while Loading, allow otherwise,
and never let one key's create block another's.

-}
isPostInFlightTests : Test
isPostInFlightTests =
    describe "isPostInFlight"
        [ test "a create already in flight for this key blocks the duplicate" <|
            \_ ->
                Dict.fromList [ ( "child", Loading ) ]
                    |> isPostInFlight "child"
                    |> Expect.equal True
        , test "a key we have never posted for is free to create" <|
            \_ ->
                Dict.fromList [ ( "child", NotAsked ) ]
                    |> isPostInFlight "child"
                    |> Expect.equal False
        , test "a key absent from the dict is free to create" <|
            \_ ->
                Dict.empty
                    |> isPostInFlight "child"
                    |> Expect.equal False
        , test "an earlier successful create does not block a later one" <|
            \_ ->
                -- A participant legitimately gets another encounter another day.
                Dict.fromList [ ( "child", Success () ) ]
                    |> isPostInFlight "child"
                    |> Expect.equal False
        , test "a failed create can be retried" <|
            \_ ->
                Dict.fromList [ ( "child", Failure Http.NetworkError ) ]
                    |> isPostInFlight "child"
                    |> Expect.equal False
        , test "a create in flight for one key does not block a different key" <|
            \_ ->
                let
                    dict : Dict String (WebData ())
                    dict =
                        Dict.fromList [ ( "sibling", Loading ) ]
                in
                ( isPostInFlight "sibling" dict, isPostInFlight "child" dict )
                    |> Expect.equal ( True, False )
        ]


{-| Diagnoses are re-generated on every measurement save, and the encounter is
saved only when they changed. An encounter stored with no diagnoses must not
count as changed.
-}
storedDiagnosesEqualTests : Test
storedDiagnosesEqualTests =
    let
        encounterJson fields =
            """{"individual_participant":"p1","scheduled_date":{"value":"2026-10-01"},"deleted":false""" ++ fields ++ "}"

        -- Nothing leaves the diagnoses field out of the stored encounter.
        diagnosesField name =
            Maybe.map (\diagnoses -> ",\"" ++ name ++ "\":" ++ diagnoses)
                >> Maybe.withDefault ""

        prenatalEqual stored generated =
            decodeString decodePrenatalEncounter
                (encounterJson (",\"prenatal_encounter_type\":\"nurse\"" ++ diagnosesField "prenatal_diagnoses" stored))
                |> Result.map (\encounter -> storedDiagnosesEqual NoPrenatalDiagnosis encounter.diagnoses generated)

        ncdEqual stored generated =
            decodeString decodeNCDEncounter (encounterJson (diagnosesField "ncd_diagnoses" stored))
                |> Result.map (\encounter -> storedDiagnosesEqual NoNCDDiagnosis encounter.diagnoses generated)
    in
    describe "storedDiagnosesEqual"
        [ test "prenatal: stored none equals no generated diagnoses" <|
            \_ ->
                prenatalEqual (Just "[\"none\"]") EverySet.empty
                    |> Expect.equal (Ok True)
        , test "prenatal: stored empty list equals no generated diagnoses" <|
            \_ ->
                prenatalEqual (Just "[]") EverySet.empty
                    |> Expect.equal (Ok True)
        , test "prenatal: stored without the field equals no generated diagnoses" <|
            \_ ->
                prenatalEqual Nothing EverySet.empty
                    |> Expect.equal (Ok True)
        , test "prenatal: stored none differs from a generated diagnosis" <|
            \_ ->
                prenatalEqual (Just "[\"none\"]") (EverySet.singleton DiagnosisChronicHypertensionImmediate)
                    |> Expect.equal (Ok False)
        , test "prenatal: a stored diagnosis differs from no generated diagnoses" <|
            \_ ->
                prenatalEqual (Just "[\"chronic-hypertension-immediate\"]") EverySet.empty
                    |> Expect.equal (Ok False)
        , test "the order of the two sets does not matter" <|
            \_ ->
                storedDiagnosesEqual NoPrenatalDiagnosis EverySet.empty (EverySet.singleton NoPrenatalDiagnosis)
                    |> Expect.equal True
        , test "NCD: stored none equals no generated diagnoses" <|
            \_ ->
                ncdEqual (Just "[\"none\"]") EverySet.empty
                    |> Expect.equal (Ok True)
        , test "NCD: a stored diagnosis differs from no generated diagnoses" <|
            \_ ->
                ncdEqual (Just "[\"renal-complications\"]") EverySet.empty
                    |> Expect.equal (Ok False)
        ]


{-| A CHW device works in one village. Its village pages (Case Management, the
Dashboard, Stock Management and the Education Session participant list) read
the village residents held in the device's in-memory data.

These tests run a village page the way the app does each time it is shown: the
page's data requests are made only where `shouldFetch` says the in-memory data
needs them, and each request is answered from what the device database holds
at that moment (`Device` below). Nothing is ever forgotten, so the tests show
what the CHW sees during one working session.

A person revision - registered here, edited here, or arrived by sync - is
applied the way the person revision handler applies it: `people` is
updated first (only when the person is already loaded there; a deleted person
is removed), then `updatePersonCaches` runs with the person's id and saved
state. Other revisions (a follow-up, an Aheza distribution) go through the
same `Backend.Utils` helpers the handler uses.

The oracle for every test is the same page opened on an empty in-memory data,
answered from the same device database: what the CHW would see right after a
fresh app start. The Dashboard reads its village follow-ups through the same
Case Management requests and the same residents, so the Case Management tests
cover it too.

-}
updatePersonCachesTests : Test
updatePersonCachesTests =
    describe "updatePersonCaches: CHW village pages follow person revisions"
        [ registeredPersonTests
        , editedInOrSyncedPersonTests
        , ahezaIssuedTests
        , educationSessionParticipantTests
        , movedOutPersonTests
        , freshStartTests
        ]


{-| What the device database holds: the people stored on the device, the
health centre's follow-ups and its village stock measurements.
-}
type alias Device =
    { followUps : FollowUpMeasurements
    , measurements : VillageStockManagementMeasurements
    , stored : Dict PersonId Person
    }


type VillagePage
    = CaseManagement
    | EducationSession
    | StockManagement



-- The village and its people.


currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2026 Time.Feb 15


now : Time.Posix
now =
    Time.millisToPosix 0


february : ( Int, Int )
february =
    ( 2, 26 )


healthCenterId : HealthCenterId
healthCenterId =
    toEntityUuid "pc-health-center"


villageId : VillageId
villageId =
    toEntityUuid "pc-village"


otherVillageId : VillageId
otherVillageId =
    toEntityUuid "pc-other-village"


educationSessionId : EducationSessionId
educationSessionId =
    toEntityUuid "pc-education-session"


{-| The CHW's village. Both villages belong to the same health centre, so the
health centre's follow-ups and Aheza distributions include people of both.
-}
village : Village
village =
    { healthCenterId = healthCenterId
    , name = "Nyange"
    , province = "Amajyepfo"
    , district = "Huye"
    , sector = "Ngoma"
    , cell = "Butare"
    , village = "Nyange"
    }


otherVillage : Village
otherVillage =
    { village | name = "Kigarama", cell = "Matyazo", village = "Kigarama" }


villages : Dict VillageId Village
villages =
    Dict.fromList [ ( villageId, village ), ( otherVillageId, otherVillage ) ]


livingIn : Village -> Person -> Person
livingIn home person =
    { person
        | province = Just home.province
        , district = Just home.district
        , sector = Just home.sector
        , cell = Just home.cell
        , village = Just home.village
    }


{-| An adult resident who is never loaded into `people` unless a test loads
her: a village page's residents list is the only place the device holds her.
-}
residentMotherId : PersonId
residentMotherId =
    toEntityUuid "pc-resident-mother"


residentMother : Person
residentMother =
    livingIn village { testPerson | name = "Resident Mother", firstName = "Resident", secondName = "Mother" }


residentChildId : PersonId
residentChildId =
    toEntityUuid "pc-resident-child"


residentChild : Person
residentChild =
    livingIn village (testChild (Date.fromCalendarDate 2024 Time.Jan 1))


{-| The person every scenario is about: an adult, so she can be an Education
Session participant.
-}
newcomerId : PersonId
newcomerId =
    toEntityUuid "pc-newcomer"


newcomer : Person
newcomer =
    { testPerson | name = "New Comer", firstName = "New", secondName = "Comer" }


newcomerHere : Person
newcomerHere =
    livingIn village newcomer


newcomerElsewhere : Person
newcomerElsewhere =
    livingIn otherVillage newcomer



-- Follow-ups and Aheza.


noFollowUps : FollowUpMeasurements
noFollowUps =
    { nutritionGroup = Dict.empty
    , nutritionIndividual = Dict.empty
    , acuteIllness = Dict.empty
    , prenatal = Dict.empty
    , wellChild = Dict.empty
    , tuberculosis = Dict.empty
    , hiv = Dict.empty
    , traceContacts = Dict.empty
    , prenatalLabs = Dict.empty
    , ncdLabs = Dict.empty
    , nextVisit = Dict.empty
    }


withFollowUpOf : PersonId -> FollowUpMeasurements -> FollowUpMeasurements
withFollowUpOf personId followUps =
    let
        followUp : NutritionFollowUp
        followUp =
            { dateMeasured = Date.fromCalendarDate 2026 Time.Feb 10
            , nurse = Nothing
            , healthCenter = Just healthCenterId
            , participantId = personId
            , deleted = False
            , encounterId = Nothing
            , value = { options = EverySet.empty, resolutionDate = Nothing, assesment = EverySet.empty }
            }
    in
    { followUps | nutritionIndividual = Dict.insert (toEntityUuid ("follow-up-" ++ fromEntityUuid personId)) followUp followUps.nutritionIndividual }


{-| Aheza given in February: 3 to the resident mother in the base fixture, 5 to
the newcomer where a scenario gives it.
-}
withAhezaOf : PersonId -> Float -> VillageStockManagementMeasurements -> VillageStockManagementMeasurements
withAhezaOf personId amount measurements =
    let
        aheza : AhezaMother
        aheza =
            { dateMeasured = Date.fromCalendarDate 2026 Time.Feb 12
            , nurse = Nothing
            , healthCenter = Just healthCenterId
            , participantId = personId
            , deleted = False
            , encounterId = Nothing
            , value = { distributedAmount = amount, distributionReason = Nothing }
            }
    in
    { measurements | ahezaMother = Dict.insert (toEntityUuid ("aheza-" ++ fromEntityUuid personId)) aheza measurements.ahezaMother }


withNewcomerAheza : VillageStockManagementMeasurements -> VillageStockManagementMeasurements
withNewcomerAheza =
    withAhezaOf newcomerId 5


supplies : StockUpdate
supplies =
    { nurse = toEntityUuid "pc-nurse"
    , dateMeasured = Date.fromCalendarDate 2025 Time.Dec 1
    , updateType = UpdateReceivingSupplies
    , quantity = 100
    , dateRecorded = Date.fromCalendarDate 2025 Time.Dec 1
    , dateExpires = Nothing
    , batchNumber = Nothing
    , supplier = Nothing
    , notes = Nothing
    , correctionReason = Nothing
    , healthCenter = healthCenterId
    , deleted = False
    , shard = Nothing
    , village = Just villageId
    , signature = ImageUrl ""
    }


{-| The device before the newcomer has anything to do with the village: two
residents, the resident mother's follow-up and her 3 Aheza.
-}
baseDevice : Device
baseDevice =
    { followUps = withFollowUpOf residentMotherId noFollowUps
    , measurements =
        { ahezaChild = Dict.empty
        , ahezaMother = Dict.empty
        , stockUpdate = Dict.fromList [ ( toEntityUuid "pc-supplies", supplies ) ]
        }
            |> withAhezaOf residentMotherId 3
    , stored = Dict.fromList [ ( residentMotherId, residentMother ), ( residentChildId, residentChild ) ]
    }


storing : PersonId -> Person -> Device -> Device
storing personId person device =
    { device | stored = Dict.insert personId person device.stored }


withNewcomerFollowUp : Device -> Device
withNewcomerFollowUp device =
    { device | followUps = withFollowUpOf newcomerId device.followUps }


withNewcomerAhezaStored : Device -> Device
withNewcomerAhezaStored device =
    { device | measurements = withNewcomerAheza device.measurements }


{-| The newcomer living in the village, with her follow-up and her 5 Aheza.
-}
deviceWithNewcomerHere : Device
deviceWithNewcomerHere =
    baseDevice
        |> storing newcomerId newcomerHere
        |> withNewcomerFollowUp
        |> withNewcomerAhezaStored


{-| The same newcomer, follow-up and Aheza, with her address in the other
village of the same health centre.
-}
deviceWithNewcomerElsewhere : Device
deviceWithNewcomerElsewhere =
    { deviceWithNewcomerHere | stored = Dict.insert newcomerId newcomerElsewhere deviceWithNewcomerHere.stored }



-- Running the device.


{-| The person revision, as the person revision handler applies it.
-}
applyPersonRevision : PersonId -> Person -> ModelIndexedDb -> ModelIndexedDb
applyPersonRevision personId person db =
    let
        people =
            if person.deleted then
                Dict.remove personId db.people

            else
                Dict.update personId (Maybe.map (always (Success person))) db.people
    in
    updatePersonCaches personId person { db | people = people }


{-| The person is loaded into `people`, as the person page or the edit form
loads them.
-}
loadPerson : PersonId -> Person -> ModelIndexedDb -> ModelIndexedDb
loadPerson personId person db =
    { db | people = Dict.insert personId (Success person) db.people }


addNewcomerFollowUp : ModelIndexedDb -> ModelIndexedDb
addNewcomerFollowUp =
    mapFollowUpMeasurements (Just healthCenterId) (withFollowUpOf newcomerId)


addNewcomerAheza : ModelIndexedDb -> ModelIndexedDb
addNewcomerAheza =
    updateVillageStockManagementCaches (Just healthCenterId) withNewcomerAheza


pageRequests : VillagePage -> ModelIndexedDb -> List MsgIndexedDb
pageRequests page db =
    case page of
        CaseManagement ->
            Pages.GlobalCaseManagement.Fetch.fetch currentDate healthCenterId (Just villageId) db

        EducationSession ->
            Pages.EducationSession.Fetch.fetch educationSessionId (Just villageId)

        StockManagement ->
            Pages.StockManagement.Fetch.fetch (ContextVillage healthCenterId villageId)


{-| The page is shown: a few rounds of its requests, each sent only when
`shouldFetch` says so and answered at once from the device database.
-}
openPage : Device -> VillagePage -> ModelIndexedDb -> ModelIndexedDb
openPage device page db =
    List.foldl (\_ -> fetchRound device page) db (List.range 1 4)


openAllPages : Device -> ModelIndexedDb -> ModelIndexedDb
openAllPages device db =
    List.foldl (openPage device) db allPages


allPages : List VillagePage
allPages =
    [ CaseManagement, EducationSession, StockManagement ]


fetchRound : Device -> VillagePage -> ModelIndexedDb -> ModelIndexedDb
fetchRound device page db =
    pageRequests page db
        |> List.foldl
            (\msg current ->
                if shouldFetch now current msg then
                    answer device msg current

                else
                    current
            )
            db


answer : Device -> MsgIndexedDb -> ModelIndexedDb -> ModelIndexedDb
answer device msg db =
    case msg of
        FetchFollowUpMeasurements id ->
            { db | followUpMeasurements = Dict.insert id (Success device.followUps) db.followUpMeasurements }

        FetchPeopleInVillage id ->
            { db | peopleInVillage = Dict.insert id (Success (storedResidentsOf id device)) db.peopleInVillage }

        FetchVillageStockManagementData hcId vId ->
            { db | villageStockManagementData = Dict.insert hcId (resolveVillageStockManagementData currentDate hcId vId db) db.villageStockManagementData }

        FetchVillageStockManagementMeasurements id ->
            { db | villageStockManagementMeasurements = Dict.insert id (Success device.measurements) db.villageStockManagementMeasurements }

        FetchVillages ->
            { db | villages = Success villages }

        _ ->
            db


{-| The device database's answer to the residents query: people stored with
exactly the village's five address fields, soft-deleted people left out.
-}
storedResidentsOf : VillageId -> Device -> Dict PersonId Person
storedResidentsOf id device =
    Dict.get id villages
        |> Maybe.map
            (\home ->
                Dict.filter
                    (\_ person ->
                        not person.deleted
                            && (person.province == Just home.province)
                            && (person.district == Just home.district)
                            && (person.sector == Just home.sector)
                            && (person.cell == Just home.cell)
                            && (person.village == Just home.village)
                    )
                    device.stored
            )
        |> Maybe.withDefault Dict.empty



-- What the pages show.


{-| Whose follow-ups Case Management (and the Dashboard) lists for the village.
-}
followUpsShown : ModelIndexedDb -> List String
followUpsShown db =
    Dict.get healthCenterId db.followUpMeasurements
        |> Maybe.andThen RemoteData.toMaybe
        |> Maybe.map
            (filterFollowUpsOfResidents (resolveVillageResidents villageId db)
                >> .nutritionIndividual
                >> Dict.values
                >> List.map (.participantId >> fromEntityUuid)
                >> List.sort
            )
        |> Maybe.withDefault []


{-| Who the Education Session offers as participants: the village's adult
residents, as the participant search filters them.
-}
participantsOffered : ModelIndexedDb -> List String
participantsOffered db =
    residentRecords db
        |> List.filter (\( _, person ) -> isPersonAnAdult currentDate person == Just True)
        |> List.map Tuple.first


{-| The village residents' records the pages read, sorted by id.
-}
residentRecords : ModelIndexedDb -> List ( String, Person )
residentRecords db =
    Dict.get villageId db.peopleInVillage
        |> Maybe.andThen RemoteData.toMaybe
        |> Maybe.map (Dict.toList >> List.map (Tuple.mapFirst fromEntityUuid) >> List.sortBy Tuple.first)
        |> Maybe.withDefault []


{-| The figures Stock Management shows for the village, month by month.
-}
stockShown : ModelIndexedDb -> WebData (List ( ( Int, Int ), { issued : Float, received : Float, currentBalance : Maybe Float, startingStock : Maybe Float } ))
stockShown db =
    Dict.get healthCenterId db.villageStockManagementData
        |> Maybe.withDefault NotAsked
        |> RemoteData.map
            (Dict.toList
                >> List.map
                    (\( month, data ) ->
                        ( month
                        , { issued = data.issued
                          , received = data.received
                          , currentBalance = data.currentBalance
                          , startingStock = data.startingStock
                          }
                        )
                    )
                >> List.sortBy Tuple.first
            )


issuedInFebruary : ModelIndexedDb -> Maybe Float
issuedInFebruary db =
    Dict.get healthCenterId db.villageStockManagementData
        |> Maybe.andThen RemoteData.toMaybe
        |> Maybe.andThen (Dict.get february)
        |> Maybe.map .issued


expectAsAfterFreshStart : Device -> VillagePage -> ModelIndexedDb -> Expectation
expectAsAfterFreshStart device page db =
    let
        fresh =
            openPage device page emptyModelIndexedDb

        compareWith shown label =
            shown db
                |> Expect.equal (shown fresh)
                |> Expect.onFail (label ++ " differs from a fresh app start")
    in
    case page of
        CaseManagement ->
            compareWith followUpsShown "Case Management follow-ups"

        EducationSession ->
            compareWith residentRecords "Village residents offered to the Education Session"

        StockManagement ->
            compareWith stockShown "Village Stock Management figures"


expectAllPagesAsAfterFreshStart : Device -> ModelIndexedDb -> Expectation
expectAllPagesAsAfterFreshStart device =
    Expect.all (List.map (expectAsAfterFreshStart device) allPages)



-- The criteria.


registeredPersonTests : Test
registeredPersonTests =
    let
        registered =
            withNewcomerFollowUp (storing newcomerId newcomerHere baseDevice)
    in
    describe "After the CHW registers a new person in their village, the person's follow-ups appear in Case Management the next time it is opened, without waiting"
        [ test "registered person not yet loaded on the device" <|
            \_ ->
                -- Case Management was in use; the CHW registers the newcomer,
                -- whose revision arrives before her person page loads her, then
                -- records a visit that creates a follow-up.
                emptyModelIndexedDb
                    |> openPage baseDevice CaseManagement
                    |> applyPersonRevision newcomerId newcomerHere
                    |> addNewcomerFollowUp
                    |> openPage registered CaseManagement
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart registered CaseManagement
                        ]
        , test "registered person already loaded on the device by her person page" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage baseDevice CaseManagement
                    |> loadPerson newcomerId newcomerHere
                    |> applyPersonRevision newcomerId newcomerHere
                    |> addNewcomerFollowUp
                    |> openPage registered CaseManagement
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart registered CaseManagement
                        ]
        , test "Case Management opened between the registration and the follow-up" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage baseDevice CaseManagement
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage (storing newcomerId newcomerHere baseDevice) CaseManagement
                    |> addNewcomerFollowUp
                    |> openPage registered CaseManagement
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart registered CaseManagement
                        ]
        ]


editedInOrSyncedPersonTests : Test
editedInOrSyncedPersonTests =
    let
        -- Registered on another device; she and her follow-up reach this
        -- device by sync.
        syncedRegistration =
            withNewcomerFollowUp (storing newcomerId newcomerHere baseDevice)

        -- She lived in the other village of the same health centre and
        -- already had a follow-up there.
        livingElsewhere =
            withNewcomerFollowUp (storing newcomerId newcomerElsewhere baseDevice)

        movedIn =
            storing newcomerId newcomerHere livingElsewhere
    in
    describe "The same holds for a person whose address is edited into the village, and for a person who arrives by sync from another device"
        [ test "address edited into the village on this device" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage livingElsewhere CaseManagement
                    |> loadPerson newcomerId newcomerElsewhere
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage movedIn CaseManagement
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart movedIn CaseManagement
                        ]
        , test "registered on another device and arriving by sync, never loaded here" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage baseDevice CaseManagement
                    |> applyPersonRevision newcomerId newcomerHere
                    |> addNewcomerFollowUp
                    |> openPage syncedRegistration CaseManagement
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart syncedRegistration CaseManagement
                        ]
        , test "follow-up arriving by sync before the person it belongs to" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage baseDevice CaseManagement
                    |> addNewcomerFollowUp
                    |> openPage (withNewcomerFollowUp baseDevice) CaseManagement
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage syncedRegistration CaseManagement
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart syncedRegistration CaseManagement
                        ]
        , test "address edited into the village on another device, arriving by sync, never loaded here" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage livingElsewhere CaseManagement
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage movedIn CaseManagement
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart movedIn CaseManagement
                        ]
        , test "address edited into the village on another device, arriving by sync while loaded here" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage livingElsewhere CaseManagement
                    |> loadPerson newcomerId newcomerElsewhere
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage movedIn CaseManagement
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart movedIn CaseManagement
                        ]
        ]


ahezaIssuedTests : Test
ahezaIssuedTests =
    describe "Aheza given to such a person counts in the village Stock Management \"Issued\" figure as soon as that page is shown"
        [ test "a newly registered person given Aheza after registering" <|
            \_ ->
                -- The resident mother's 3 were counted before; the newcomer's
                -- 5 must join them.
                emptyModelIndexedDb
                    |> openPage baseDevice StockManagement
                    |> applyPersonRevision newcomerId newcomerHere
                    |> addNewcomerAheza
                    |> openPage deviceWithNewcomerHere StockManagement
                    |> Expect.all
                        [ issuedInFebruary >> Expect.equal (Just 8)
                        , expectAsAfterFreshStart deviceWithNewcomerHere StockManagement
                        ]
        , test "a person given Aheza while living elsewhere, then edited into the village" <|
            \_ ->
                -- The Aheza was already among the health centre's measurements
                -- and the village figure was calculated without her.
                emptyModelIndexedDb
                    |> openPage deviceWithNewcomerElsewhere StockManagement
                    |> loadPerson newcomerId newcomerElsewhere
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage deviceWithNewcomerHere StockManagement
                    |> Expect.all
                        [ issuedInFebruary >> Expect.equal (Just 8)
                        , expectAsAfterFreshStart deviceWithNewcomerHere StockManagement
                        ]
        , test "a person arriving by sync after her Aheza, with the page shown in between" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage baseDevice StockManagement
                    |> addNewcomerAheza
                    |> openPage (withNewcomerAhezaStored baseDevice) StockManagement
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage deviceWithNewcomerHere StockManagement
                    |> Expect.all
                        [ issuedInFebruary >> Expect.equal (Just 8)
                        , expectAsAfterFreshStart deviceWithNewcomerHere StockManagement
                        ]
        , test "a person arriving by sync after her Aheza, the page not shown in between" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage baseDevice StockManagement
                    |> addNewcomerAheza
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage deviceWithNewcomerHere StockManagement
                    |> Expect.all
                        [ issuedInFebruary >> Expect.equal (Just 8)
                        , expectAsAfterFreshStart deviceWithNewcomerHere StockManagement
                        ]
        ]


educationSessionParticipantTests : Test
educationSessionParticipantTests =
    let
        registered =
            storing newcomerId newcomerHere baseDevice

        livingElsewhere =
            storing newcomerId newcomerElsewhere baseDevice
    in
    describe "Such a person can be picked as an Education Session participant"
        [ test "a newly registered person" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage baseDevice EducationSession
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage registered EducationSession
                    |> Expect.all
                        [ participantsOffered >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart registered EducationSession
                        ]
        , test "a person whose address is edited into the village" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage livingElsewhere EducationSession
                    |> loadPerson newcomerId newcomerElsewhere
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage registered EducationSession
                    |> Expect.all
                        [ participantsOffered >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart registered EducationSession
                        ]
        , test "a person arriving by sync from another device" <|
            \_ ->
                emptyModelIndexedDb
                    |> openPage baseDevice EducationSession
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openPage registered EducationSession
                    |> Expect.all
                        [ participantsOffered >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , expectAsAfterFreshStart registered EducationSession
                        ]
        ]


movedOutPersonTests : Test
movedOutPersonTests =
    let
        -- The newcomer lived in the village with a follow-up and 5 Aheza; her
        -- address is edited to the other village of the same health centre.
        movedOut page loaded =
            emptyModelIndexedDb
                |> openPage deviceWithNewcomerHere page
                |> (if loaded then
                        loadPerson newcomerId newcomerHere

                    else
                        identity
                   )
                |> applyPersonRevision newcomerId newcomerElsewhere
                |> openPage deviceWithNewcomerElsewhere page
    in
    describe "A person whose address is edited to another village leaves the village pages the same way"
        [ test "Case Management no longer lists her follow-up" <|
            \_ ->
                movedOut CaseManagement True
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-resident-mother" ]
                        , expectAsAfterFreshStart deviceWithNewcomerElsewhere CaseManagement
                        ]
        , test "Stock Management Issued no longer counts her Aheza" <|
            \_ ->
                movedOut StockManagement True
                    |> Expect.all
                        [ issuedInFebruary >> Expect.equal (Just 3)
                        , expectAsAfterFreshStart deviceWithNewcomerElsewhere StockManagement
                        ]
        , test "the Education Session no longer offers her" <|
            \_ ->
                movedOut EducationSession True
                    |> Expect.all
                        [ participantsOffered >> Expect.equal [ "pc-resident-mother" ]
                        , expectAsAfterFreshStart deviceWithNewcomerElsewhere EducationSession
                        ]
        , test "moved on another device and arriving by sync, never loaded here" <|
            \_ ->
                movedOut CaseManagement False
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-resident-mother" ]
                        , expectAsAfterFreshStart deviceWithNewcomerElsewhere CaseManagement
                        ]
        ]


freshStartTests : Test
freshStartTests =
    let
        deletedNewcomer =
            { newcomerHere | deleted = True }

        renamedMother =
            { residentMother | name = "Resident Mother Renamed", secondName = "Renamed" }

        withRenamedMother =
            storing residentMotherId renamedMother baseDevice

        -- Registered in the other village: nothing the village pages show
        -- changes, though her follow-up and Aheza belong to the same health
        -- centre.
        registeredElsewhere =
            deviceWithNewcomerElsewhere
    in
    describe "In every case the village pages show what they would show right after a fresh app start"
        [ test "all village pages after a registration, a follow-up and Aheza" <|
            \_ ->
                emptyModelIndexedDb
                    |> openAllPages baseDevice
                    |> applyPersonRevision newcomerId newcomerHere
                    |> addNewcomerFollowUp
                    |> addNewcomerAheza
                    |> openAllPages deviceWithNewcomerHere
                    |> expectAllPagesAsAfterFreshStart deviceWithNewcomerHere
        , test "all village pages after a move out of the village" <|
            \_ ->
                emptyModelIndexedDb
                    |> openAllPages deviceWithNewcomerHere
                    |> loadPerson newcomerId newcomerHere
                    |> applyPersonRevision newcomerId newcomerElsewhere
                    |> openAllPages deviceWithNewcomerElsewhere
                    |> expectAllPagesAsAfterFreshStart deviceWithNewcomerElsewhere
        , test "a resident who is deleted leaves every village page" <|
            \_ ->
                -- The deleted person keeps her village address; the device
                -- database leaves soft-deleted people out of the residents.
                let
                    deleted =
                        storing newcomerId deletedNewcomer deviceWithNewcomerHere
                in
                emptyModelIndexedDb
                    |> openAllPages deviceWithNewcomerHere
                    |> loadPerson newcomerId newcomerHere
                    |> applyPersonRevision newcomerId deletedNewcomer
                    |> openAllPages deleted
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-resident-mother" ]
                        , participantsOffered >> Expect.equal [ "pc-resident-mother" ]
                        , issuedInFebruary >> Expect.equal (Just 3)
                        , expectAllPagesAsAfterFreshStart deleted
                        ]
        , test "a resident edited without leaving the village is shown as edited" <|
            \_ ->
                emptyModelIndexedDb
                    |> openAllPages baseDevice
                    |> loadPerson residentMotherId residentMother
                    |> applyPersonRevision residentMotherId renamedMother
                    |> openAllPages withRenamedMother
                    |> expectAllPagesAsAfterFreshStart withRenamedMother
        , test "a person registered in another village changes nothing on the village pages" <|
            \_ ->
                emptyModelIndexedDb
                    |> openAllPages baseDevice
                    |> applyPersonRevision newcomerId newcomerElsewhere
                    |> addNewcomerFollowUp
                    |> addNewcomerAheza
                    |> openAllPages registeredElsewhere
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-resident-mother" ]
                        , participantsOffered >> Expect.equal [ "pc-resident-mother" ]
                        , issuedInFebruary >> Expect.equal (Just 3)
                        , expectAllPagesAsAfterFreshStart registeredElsewhere
                        ]
        , test "a registration before any village page was opened" <|
            \_ ->
                emptyModelIndexedDb
                    |> applyPersonRevision newcomerId newcomerHere
                    |> openAllPages deviceWithNewcomerHere
                    |> expectAllPagesAsAfterFreshStart deviceWithNewcomerHere
        , test "the fresh start the tests compare with shows the newcomer on every village page" <|
            \_ ->
                -- Checks the oracle itself: a fresh start lists her follow-up,
                -- counts her 5 Aheza with the resident mother's 3, and offers
                -- her as a participant.
                emptyModelIndexedDb
                    |> openAllPages deviceWithNewcomerHere
                    |> Expect.all
                        [ followUpsShown >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , participantsOffered >> Expect.equal [ "pc-newcomer", "pc-resident-mother" ]
                        , issuedInFebruary >> Expect.equal (Just 8)
                        ]
        ]


{-| The nightly server clean-up keeps the newest copy of a duplicated
measurement and marks the other copies deleted. A device with the encounter
open then downloads both the kept copy and the deletion, in either order.
`resolveMeasurementSlot` decides what the encounter's measurement field holds
after each downloaded revision; these scenarios replay the revisions in the
order a sync delivers them.
-}
resolveMeasurementSlotTests : Test
resolveMeasurementSlotTests =
    let
        -- The kept copy holds 87.5 cm; the duplicate the server deletes holds
        -- 86 cm, so a test can tell which value the encounter would show.
        kept =
            heightCopy "kept" (HeightInCm 87.5)

        duplicate =
            heightCopy "duplicate" (HeightInCm 86)

        secondDuplicate =
            heightCopy "second-duplicate" (HeightInCm 85)

        shownValue =
            Maybe.map (Tuple.second >> .value)

        shownId =
            Maybe.map (Tuple.first >> fromEntityUuid)
    in
    describe "resolveMeasurementSlot"
        [ test "with an encounter open, a sync that brings the deletion of a duplicate leaves the kept measurement shown as done, with its value" <|
            \_ ->
                -- The device shows the kept copy; the deletion of the other
                -- copy arrives.
                Just kept
                    |> applyRevisions [ deletionOf duplicate ]
                    |> Expect.equal (Just kept)
        , describe "this holds whether the deletion arrives before or after the kept copy"
            [ test "the deletion arrives after the kept copy, on a device that showed the duplicate" <|
                \_ ->
                    -- The order the issue reports: the device showed the copy
                    -- that is later deleted, the kept copy arrives, then the
                    -- deletion.
                    Just duplicate
                        |> applyRevisions [ kept, deletionOf duplicate ]
                        |> Expect.equal (Just kept)
            , test "the deletion arrives before the kept copy, on a device that showed the duplicate" <|
                \_ ->
                    Just duplicate
                        |> applyRevisions [ deletionOf duplicate, kept ]
                        |> Expect.equal (Just kept)
            , test "the deletion arrives after the kept copy, on a device that showed nothing yet" <|
                \_ ->
                    -- First encounter with both copies: the encounter was
                    -- opened before either reached the device.
                    Nothing
                        |> applyRevisions [ kept, deletionOf duplicate ]
                        |> Expect.equal (Just kept)
            , test "the deletion arrives before the kept copy, on a device that showed nothing yet" <|
                \_ ->
                    Nothing
                        |> applyRevisions [ deletionOf duplicate, kept ]
                        |> Expect.equal (Just kept)
            , test "the deletion arrives before the kept copy is downloaded again, on a device that already showed it" <|
                \_ ->
                    Just kept
                        |> applyRevisions [ deletionOf duplicate, kept ]
                        |> Expect.equal (Just kept)
            , test "several duplicates deleted after the kept copy arrives leave the kept copy" <|
                \_ ->
                    -- Three copies on the server: the clean-up deletes two.
                    Just duplicate
                        |> applyRevisions [ kept, deletionOf duplicate, deletionOf secondDuplicate ]
                        |> Expect.equal (Just kept)
            , test "the same deletion downloaded twice leaves the kept copy" <|
                \_ ->
                    Just kept
                        |> applyRevisions [ deletionOf duplicate, deletionOf duplicate ]
                        |> Expect.equal (Just kept)
            ]
        , describe "it holds for every encounter type"
            [ test "Prenatal: danger signs" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (dangerSignsCopy "kept" (dangerSignsValue Convulsions))
                        (dangerSignsCopy "duplicate" (dangerSignsValue AbdominalPain))
            , test "Acute Illness: malaria testing" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (malariaTestingCopy "kept" RapidTestPositive)
                        (malariaTestingCopy "duplicate" RapidTestNegative)
            , test "Nutrition: height" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion kept duplicate
            , test "Well Child: MUAC" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (wellChildMuacCopy "kept" (MuacInCm 13.5))
                        (wellChildMuacCopy "duplicate" (MuacInCm 12))
            , test "NCD: family planning" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (ncdFamilyPlanningCopy "kept" (EverySet.singleton Condoms))
                        (ncdFamilyPlanningCopy "duplicate" (EverySet.singleton CycleBeads))
            , test "HIV: health education" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (hivHealthEducationCopy "kept" (EverySet.singleton EducationPositiveResult))
                        (hivHealthEducationCopy "duplicate" (EverySet.singleton EducationSaferSexPractices))
            , test "Tuberculosis: DOT" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (tuberculosisDOTCopy "kept" { sign = DOTPositive, medicationDistributionSign = DOTPositive })
                        (tuberculosisDOTCopy "duplicate" { sign = DOTNegativeTakenToday, medicationDistributionSign = DOTNegativeTakenToday })
            , test "Child Scoreboard: BCG immunisation" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (bcgImmunisationCopy "kept" (vaccinationValue AdministeredToday))
                        (bcgImmunisationCopy "duplicate" (vaccinationValue AdministeredPreviously))
            , test "Home Visit: feeding" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (feedingCopy "kept" { signs = EverySet.singleton ReceiveSupplement, supplementType = Rutf, sachetsPerDay = 2 })
                        (feedingCopy "duplicate" { signs = EverySet.singleton RationPresentAtHome, supplementType = FortifiedPorridge, sachetsPerDay = 1 })
            , test "Family Nutrition: the mother's MUAC" <|
                \_ ->
                    keptCopySurvivesDuplicateDeletion
                        (muacMotherCopy "kept" (MuacInCm 24))
                        (muacMotherCopy "duplicate" (MuacInCm 22))
            , familyNutritionChildEntriesTests
            ]
        , test "the progress report and the Patient Record keep showing the kept value" <|
            \_ ->
                -- Both read the measurement the encounter holds. After the
                -- kept copy and then the deletion of the duplicate, that is
                -- the kept 87.5 cm, not the deleted 86 cm and not nothing.
                Just duplicate
                    |> applyRevisions [ kept, deletionOf duplicate ]
                    |> shownValue
                    |> Expect.equal (Just (HeightInCm 87.5))
        , describe "a save made in that encounter afterwards runs its assessments with the kept value"
            [ test "after the deletion of a duplicate the encounter still holds the kept copy, by its id and value" <|
                \_ ->
                    -- A save runs its assessments over the measurements the
                    -- encounter holds, so the kept copy must still be there.
                    Just kept
                        |> applyRevisions [ deletionOf duplicate ]
                        |> Expect.all
                            [ shownId >> Expect.equal (Just "kept")
                            , shownValue >> Expect.equal (Just (HeightInCm 87.5))
                            ]
            , test "an edit of the kept copy arriving after the deletion is what the encounter then holds" <|
                \_ ->
                    let
                        edited =
                            heightCopy "kept" (HeightInCm 88)
                    in
                    Just kept
                        |> applyRevisions [ deletionOf duplicate, edited ]
                        |> Expect.equal (Just edited)
            ]
        , describe "when the measurement the device shows is itself deleted, it disappears from the encounter, as today"
            [ test "the shown copy's deletion empties the field" <|
                \_ ->
                    Just kept
                        |> applyRevisions [ deletionOf kept ]
                        |> Expect.equal Nothing
            , test "the shown copy's deletion empties the field even when the stored copy was edited since" <|
                \_ ->
                    -- The device holds 87.5 cm; the deleted revision carries
                    -- an older value of the same measurement.
                    Just kept
                        |> applyRevisions [ deletionOf (heightCopy "kept" (HeightInCm 80)) ]
                        |> Expect.equal Nothing
            , test "the shown copy's deletion after a duplicate's deletion empties the field" <|
                \_ ->
                    Just kept
                        |> applyRevisions [ deletionOf duplicate, deletionOf kept ]
                        |> Expect.equal Nothing
            , test "a deletion arriving when the field is empty leaves it empty" <|
                \_ ->
                    Nothing
                        |> applyRevisions [ deletionOf duplicate ]
                        |> Expect.equal Nothing
            , test "a copy that is not deleted fills an empty field" <|
                \_ ->
                    Nothing
                        |> applyRevisions [ kept ]
                        |> Expect.equal (Just kept)
            , test "an edit of the shown copy replaces it" <|
                \_ ->
                    let
                        edited =
                            heightCopy "kept" (HeightInCm 88)
                    in
                    Just kept
                        |> applyRevisions [ edited ]
                        |> Expect.equal (Just edited)
            ]
        ]


{-| Family Nutrition keeps a child measurement per participant, and each
downloaded revision updates the participant's entry with
`Dict.update participantId (resolveMeasurementSlot uuid data)`.
-}
familyNutritionChildEntriesTests : Test
familyNutritionChildEntriesTests =
    let
        firstChild =
            toEntityUuid "first-child"

        secondChild =
            toEntityUuid "second-child"

        firstChildKept =
            muacChildCopy "first-child-kept" (MuacInCm 13)

        firstChildDuplicate =
            muacChildCopy "first-child-duplicate" (MuacInCm 11)

        secondChildShown =
            muacChildCopy "second-child-shown" (MuacInCm 14)

        applyChildRevisions participantId revisions entries =
            List.foldl
                (\( uuid, data ) ->
                    Dict.update participantId (resolveMeasurementSlot uuid data)
                )
                entries
                revisions
    in
    describe "Family Nutrition: the children's MUAC"
        [ test "the deletion of a child's duplicate after the kept copy leaves the kept copy" <|
            \_ ->
                Dict.fromList [ ( firstChild, firstChildDuplicate ) ]
                    |> applyChildRevisions firstChild [ firstChildKept, deletionOf firstChildDuplicate ]
                    |> Expect.equal (Dict.fromList [ ( firstChild, firstChildKept ) ])
        , test "the deletion of a child's duplicate leaves the other children's entries" <|
            \_ ->
                Dict.fromList [ ( firstChild, firstChildKept ), ( secondChild, secondChildShown ) ]
                    |> applyChildRevisions firstChild [ deletionOf firstChildDuplicate ]
                    |> Expect.equal (Dict.fromList [ ( firstChild, firstChildKept ), ( secondChild, secondChildShown ) ])
        , test "the deletion of a duplicate for a child with no entry adds no entry" <|
            \_ ->
                Dict.fromList [ ( secondChild, secondChildShown ) ]
                    |> applyChildRevisions firstChild [ deletionOf firstChildDuplicate ]
                    |> Expect.equal (Dict.fromList [ ( secondChild, secondChildShown ) ])
        , test "the deletion of the copy a child's entry shows removes only that child's entry" <|
            \_ ->
                Dict.fromList [ ( firstChild, firstChildKept ), ( secondChild, secondChildShown ) ]
                    |> applyChildRevisions firstChild [ deletionOf firstChildKept ]
                    |> Expect.equal (Dict.fromList [ ( secondChild, secondChildShown ) ])
        ]


{-| Replays downloaded revisions, oldest first, over what a measurement field
held before them.
-}
applyRevisions :
    List ( id, { a | deleted : Bool } )
    -> Maybe ( id, { a | deleted : Bool } )
    -> Maybe ( id, { a | deleted : Bool } )
applyRevisions revisions slot =
    List.foldl (\( uuid, data ) -> resolveMeasurementSlot uuid data) slot revisions


{-| The revision the clean-up produces for a copy it deletes: the same
measurement, marked deleted.
-}
deletionOf : ( id, { a | deleted : Bool } ) -> ( id, { a | deleted : Bool } )
deletionOf =
    Tuple.mapSecond (\data -> { data | deleted = True })


{-| The device shows the duplicate; the kept copy arrives, then the deletion of
the duplicate. The field must end up holding the kept copy.
-}
keptCopySurvivesDuplicateDeletion : ( id, { a | deleted : Bool } ) -> ( id, { a | deleted : Bool } ) -> Expectation
keptCopySurvivesDuplicateDeletion kept duplicate =
    Just duplicate
        |> applyRevisions [ kept, deletionOf duplicate ]
        |> Expect.equal (Just kept)


{-| A live copy of a measurement taken in one encounter. Copies of the same
measurement differ only in their uuid and value.
-}
measurementCopy : String -> value -> ( EntityUuid idType, Measurement (EntityUuid encounterType) value )
measurementCopy uuid value =
    ( toEntityUuid uuid
    , { dateMeasured = Date.fromCalendarDate 2026 Time.Nov 30
      , nurse = Nothing
      , healthCenter = Nothing
      , participantId = toEntityUuid "participant"
      , deleted = False
      , encounterId = Just (toEntityUuid "encounter")
      , value = value
      }
    )


bcgImmunisationCopy : String -> VaccinationValue -> ( ChildScoreboardBCGImmunisationId, ChildScoreboardBCGImmunisation )
bcgImmunisationCopy =
    measurementCopy


dangerSignsCopy : String -> DangerSignsValue -> ( DangerSignsId, DangerSigns )
dangerSignsCopy =
    measurementCopy


dangerSignsValue : DangerSign -> DangerSignsValue
dangerSignsValue sign =
    { signs = EverySet.singleton sign
    , postpartumMother = EverySet.empty
    , postpartumChild = EverySet.empty
    }


feedingCopy : String -> NutritionFeedingValue -> ( NutritionFeedingId, NutritionFeeding )
feedingCopy =
    measurementCopy


heightCopy : String -> HeightInCm -> ( NutritionHeightId, NutritionHeight )
heightCopy =
    measurementCopy


hivHealthEducationCopy : String -> HIVHealthEducationValue -> ( HIVHealthEducationId, HIVHealthEducation )
hivHealthEducationCopy =
    measurementCopy


malariaTestingCopy : String -> RapidTestResult -> ( MalariaTestingId, MalariaTesting )
malariaTestingCopy =
    measurementCopy


muacChildCopy : String -> MuacInCm -> ( FamilyNutritionMuacChildId, FamilyNutritionMuacChild )
muacChildCopy =
    measurementCopy


muacMotherCopy : String -> MuacInCm -> ( FamilyNutritionMuacMotherId, FamilyNutritionMuacMother )
muacMotherCopy =
    measurementCopy


ncdFamilyPlanningCopy : String -> NCDFamilyPlanningValue -> ( NCDFamilyPlanningId, NCDFamilyPlanning )
ncdFamilyPlanningCopy =
    measurementCopy


tuberculosisDOTCopy : String -> TuberculosisDOTValue -> ( TuberculosisDOTId, TuberculosisDOT )
tuberculosisDOTCopy =
    measurementCopy


vaccinationValue : AdministrationNote -> VaccinationValue
vaccinationValue note =
    { administeredDoses = EverySet.singleton VaccineDoseFirst
    , administrationDates = EverySet.singleton (Date.fromCalendarDate 2026 Time.Nov 30)
    , administrationNote = note
    }


wellChildMuacCopy : String -> MuacInCm -> ( WellChildMuacId, WellChildMuac )
wellChildMuacCopy =
    measurementCopy
