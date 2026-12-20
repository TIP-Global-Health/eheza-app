module Pages.GroupEncounterTypes.Fetch exposing (fetch)

import Backend.Entities exposing (..)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb)


fetch : Maybe VillageId -> ModelIndexedDb -> List MsgIndexedDb
fetch _ _ =
    []
