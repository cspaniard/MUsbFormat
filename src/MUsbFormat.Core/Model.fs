namespace MUsbFormat.Core

open MUsbFormat.Domain

type RunState = {
    RunPlan: Plan
    Done: Step list
    CurrentStep: Step
    RemainingSteps: Step list
    Cancelling: bool
}

type FailureInfo = {
    FailPlan: Plan
    Reason: FormatError
    Completed: Step list
}

/// Failed colisiona con StepError.Failed: en Core siempre se escribe Phase.Failed.
type Phase =
    | Idle
    | Confirming of Plan
    | Running of RunState
    | Finished of Plan
    | Failed of FailureInfo

type FormState = {
    FormFs: FsKind
    FormLabel: string
    FormLayout: Layout
    FormErase: EraseMode
}

type Model = {
    RawObjects: RawObjects option
    PendingChanges: DbusChange list       // Mas reciente primero. Solo se acumula mientras Raw es None.
    LoadError: ReadError option
    Selection: BlockId option
    Form: FormState
    Rejection: FormatError option
    Phase: Phase
}

type Effect =
    | LoadSnapshot
    | RunStep of Step
    | CancelJob of jobPath: string

type Msg =
    | SignalsReady
    | SignalsFailed of ReadError
    | DbusChanged of DbusChange
    | SnapshotLoaded of Result<RawObjects, ReadError>
    | RetryLoad
    | SelectDisk of BlockId option
    | SetFs of FsKind
    | SetLabel of string
    | SetLayout of Layout
    | SetErase of EraseMode
    | RequestConfirm
    | CancelConfirm
    | ConfirmStart
    | StepFinished of Step * Result<unit, StepError>
    | Dismiss
    | CancelRun
    | CancelRequested of Result<unit, StepError>

module Model =

    /// Valores por defecto de la UI, faciles de cambiar.
    let initial: Model = {
        RawObjects = None
        PendingChanges = []
        LoadError = None
        Selection = None
        Form = {
            FormFs = ExFat
            FormLabel = ""
            FormLayout = PartitionTable Gpt
            FormErase = Quick
        }
        Rejection = None
        Phase = Idle
    }

    /// Derivado de Raw bajo demanda: no se duplica estado en el Model.
    let snapshot (model: Model) : DeviceSnapshot option =
        model.RawObjects |> Option.map ToDevices.toDevices

    /// Progreso del job activo sobre el disco del plan, solo mientras se ejecuta.
    let runningJob (model: Model) : JobInfo option =

        match model.Phase with
        | Running run ->
            model.RawObjects
            |> Option.bind (fun rawObjects -> Jobs.latest (Plan.target run.RunPlan).Block rawObjects)
        | Idle | Confirming _ | Finished _ | Failed _ -> None

    /// La ventana no se puede cerrar mientras se escribe en el disco.
    let canClose (model: Model) : bool =

        match model.Phase with
        | Running _ -> false
        | Idle | Confirming _ | Finished _ | Failed _ -> true

    /// Solo los pens, en orden estable por path.
    let penDrives (model: Model) : Disk list =

        match snapshot model with
        | None -> []
        | Some deviceSnapshot ->
            deviceSnapshot.Disks
            |> List.filter Eligibility.isPenDrive
            |> List.sortBy (fun disk -> BlockId.value disk.Block)

    /// Manual si sigue presente; si no, el unico pen que quede.
    let effectiveSelection (model: Model) : BlockId option =
        let pens = penDrives model

        match model.Selection, pens with
        | Some id, _ when pens |> List.exists (fun disk -> disk.Block = id) -> Some id
        | _, [ only ] -> Some only.Block
        | _ -> None
