module Pages.GroupEncounterTypes.Fetch exposing (fetch)

import Backend.Entities exposing (..)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb)
import Pages.Clinical.Fetch


{-| Group Assessment opens, or creates, today's session of the village's
group, so the page needs the same data as the Clinical page.
-}
fetch : Maybe VillageId -> ModelIndexedDb -> List MsgIndexedDb
fetch =
    Pages.Clinical.Fetch.fetch
