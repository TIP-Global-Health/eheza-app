module Pages.Dashboard.Fetch exposing (fetch)

import Backend.Entities exposing (..)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..))
import Gizra.NominalDate exposing (NominalDate)
import Maybe.Extra exposing (isJust)
import Pages.Dashboard.Model exposing (Model)
import Pages.GlobalCaseManagement.Fetch
import Pages.Utils exposing (resolveSelectedDateForMonthSelector)


fetch : NominalDate -> HealthCenterId -> ModelIndexedDb -> Model -> List MsgIndexedDb
fetch currentDate healthCenterId db model =
    [ FetchVillages, FetchComputedDashboard healthCenterId ]
        ++ (if isJust model.selectedVillageFilter then
                -- Follow ups are counted as of the selected month, so the visits
                -- of those open at its end are needed, resolved since or not.
                Pages.GlobalCaseManagement.Fetch.fetch
                    (resolveSelectedDateForMonthSelector currentDate model.monthGap)
                    healthCenterId
                    model.selectedVillageFilter
                    db

            else
                []
           )
