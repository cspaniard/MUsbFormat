namespace MUsbFormat.App

open Elmish
open MUsbFormat.Core
open MUsbFormat.Infrastructure

module Interpreter =

    /// Traduce un Effect a un Cmd. Las operaciones del cliente no lanzan:
    /// el manejador de excepciones es solo una red de seguridad.
    let run (client: IUDisksClient) (effect: Effect) : Cmd<Msg> =

        match effect with
        | LoadSnapshot ->
            Cmd.OfAsync.either client.GetManagedObjects ()
                SnapshotLoaded
                (fun ex -> SnapshotLoaded (Error (Unavailable ex.Message)))
        | RunStep step ->
            Cmd.OfAsync.either client.Execute step
                (fun outcome -> StepFinished (step, outcome))
                (fun ex -> StepFinished (step, Error (ErrorMap.ofException ex)))
        | CancelJob jobPath ->
            Cmd.OfAsync.either client.CancelJob jobPath
                CancelRequested
                (fun ex -> CancelRequested (Error (ErrorMap.ofException ex)))
