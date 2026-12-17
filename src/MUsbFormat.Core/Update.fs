namespace MUsbFormat.Core

open MUsbFormat.Domain

module Update =

    // —— Matchers totales sobre Phase: único sitio donde el compilador
    // avisa si se añade una fase nueva. ——

    let private isIdle (phase: Phase) : bool =
        match phase with
        | Idle -> true
        | Confirming _ | Running _ | Finished _ | Phase.Failed _ -> false

    let private confirmingPlan (phase: Phase) : Plan option =
        match phase with
        | Confirming plan -> Some plan
        | Idle | Running _ | Finished _ | Phase.Failed _ -> None

    let private runningState (phase: Phase) : RunState option =
        match phase with
        | Running run -> Some run
        | Idle | Confirming _ | Finished _ | Phase.Failed _ -> None

    /// Dismiss solo cierra avisos finales.
    let private canDismiss (phase: Phase) : bool =
        match phase with
        | Finished _ | Phase.Failed _ -> true
        | Idle | Confirming _ | Running _ -> false

    let private onChange (change: DbusChange) (model: Model) : Model =
        match model.RawObjects with
        | None -> { model with PendingChanges = change :: model.PendingChanges }
        | Some objects -> { model with RawObjects = Some (Raw.applyChange change objects) }

    /// El snapshot solo vale mientras Raw es None. Si ya hay Raw, un snapshot tardio
    /// o duplicado se ignora: los cambios aplicados desde entonces no estan en ningun buffer.
    let private onSnapshot (outcome: Result<RawObjects, ReadError>) (model: Model) : Model =
        match outcome, model.RawObjects with
        | Ok objects, None ->
            { model with
                RawObjects = Some (Raw.applyAll (List.rev model.PendingChanges) objects)
                PendingChanges = []
                LoadError = None }
        | Error err, None -> { model with LoadError = Some err }
        | _, Some _ -> model

    /// Solo se edita en Idle. Cualquier edicion limpia el rechazo anterior.
    let private whenIdle (edit: Model -> Model) (model: Model) : Model * Effect list =

        if isIdle model.Phase then
            { edit model with Rejection = None }, []
        else
            model, []

    let private planFor (snapshot: DeviceSnapshot) (selected: BlockId) (form: FormState) : Result<Plan, FormatError> =

        match snapshot.Disks |> List.tryFind (fun disk -> disk.Block = selected) with
        | None -> Error (Stale DiskGone)
        | Some disk ->
            match Eligibility.check disk with
            | Error problems -> Error (NotEligible problems)
            | Ok target ->
                FormatRequest.create snapshot.Caps target form.FormFs form.FormLabel
                                     form.FormLayout form.FormErase
                |> Result.map Planner.plan
                |> Result.mapError InvalidRequest

    let private requestConfirm (model: Model) : Model * Effect list =

        match isIdle model.Phase, Model.snapshot model, Model.effectiveSelection model with
        | true, Some snapshot, Some selected ->
            match planFor snapshot selected model.Form with
            | Ok plan -> { model with Phase = Confirming plan; Rejection = None }, []
            | Error problem -> { model with Rejection = Some problem }, []

        | _ -> model, []

    /// Revalida contra el Raw mas reciente justo antes del primer paso.
    let private confirmStart (model: Model) : Model * Effect list =

        match confirmingPlan model.Phase with
        | Some plan ->
            let diskList =
                Model.snapshot model |> Option.map _.Disks |> Option.defaultValue []

            match Plan.revalidate diskList plan with
            | Ok valid ->
                let firstStep, remainingSteps = Plan.start valid
                let runState = { RunPlan = valid; Done = []; CurrentStep = firstStep
                                 RemainingSteps = remainingSteps ; Cancelling = false }

                { model with Phase = Running runState }, [ RunStep firstStep ]
            | Error why ->
                let failure = { FailPlan = plan; Reason = Stale why; Completed = [] }
                { model with Phase = Phase.Failed failure }, []

        | None -> model, []

    let private advance (runState: RunState) (model: Model) : Model * Effect list =

        match runState.RemainingSteps with
        | [] -> { model with Phase = Finished runState.RunPlan }, []
        | nextStep :: remainingSteps ->
            let progressed = {
                runState with
                    Done = runState.Done @ [ runState.CurrentStep ]
                    CurrentStep = nextStep; RemainingSteps = remainingSteps ; Cancelling = false
            }

            { model with Phase = Running progressed }, [ RunStep nextStep ]

    /// Solo cuenta el resultado del paso en curso: cualquier otro mensaje se ignora.
    /// El avance no consulta Raw (ver el orden no determinista de job y propiedades).
    let private stepFinished (step: Step) (outcome: Result<unit, StepError>) (model: Model) : Model * Effect list =

        match runningState model.Phase, outcome with
        | Some run, Ok () when run.CurrentStep = step -> advance run model
        | Some run, Error err when run.CurrentStep = step ->
            let failure = { FailPlan = run.RunPlan; Reason = StepFailed (step, err); Completed = run.Done }
            { model with Phase = Phase.Failed failure }, []

        | _ -> model, []

    /// Si el pen elegido a mano desaparece, se olvida la eleccion. Solo en Idle.
    let private reconcileSelection (model: Model) : Model =

        match isIdle model.Phase, model.RawObjects, model.Selection with
        | true, Some _, Some id when not (Model.penDrives model |> List.exists (fun disk -> disk.Block = id)) ->
            { model with Selection = None }

        | _ -> model

    /// Cancela el job en curso, solo si es cancelable y aun no se pidio.
    let private cancelRun (model: Model) : Model * Effect list =

        match runningState model.Phase, model.RawObjects with
        | Some runState, Some objects when not runState.Cancelling ->
            match Jobs.latest (Plan.target runState.RunPlan).Block objects with
            | Some job when job.JobCancelable ->
                { model with Phase = Running { runState with Cancelling = true } }, [ CancelJob job.JobPath ]
            | _ -> model, []

        | _ -> model, []

    /// Si la peticion de cancelar falla, se permite reintentar. Si va bien, el resultado
    /// real llega como StepFinished con Cancelled.
    let private cancelRequested (outcome: Result<unit, StepError>) (model: Model) : Model * Effect list =

        match runningState model.Phase, outcome with
        | Some run, Error _ -> { model with Phase = Running { run with Cancelling = false } }, []

        | _ -> model, []

    let private step (msg: Msg) (model: Model) : Model * Effect list =

        match msg with
        | SignalsReady ->
            match model.RawObjects with
            | None -> model, [ LoadSnapshot ]
            | Some _ -> model, []
        | SignalsFailed err -> { model with LoadError = Some err }, []
        | DbusChanged change -> onChange change model, []
        | SnapshotLoaded outcome -> onSnapshot outcome model, []
        | RetryLoad ->
            match model.RawObjects, model.LoadError with
            | None, Some _ -> { model with LoadError = None }, [ LoadSnapshot ]
            | _ -> model, []
        | SelectDisk selected -> whenIdle (fun m -> { m with Selection = selected }) model
        | SetFs fs -> whenIdle (fun m -> { m with Form.FormFs = fs }) model
        | SetLabel text -> whenIdle (fun m -> { m with Form.FormLabel = text }) model
        | SetLayout layout -> whenIdle (fun m -> { m with Form.FormLayout = layout }) model
        | SetErase erase -> whenIdle (fun m -> { m with Form.FormErase = erase }) model
        | RequestConfirm -> requestConfirm model
        | ConfirmStart -> confirmStart model
        | StepFinished (step, outcome) -> stepFinished step outcome model
        | CancelConfirm ->
            match confirmingPlan model.Phase with
            | Some _ -> { model with Phase = Idle }, []
            | None -> model, []
        | CancelRun -> cancelRun model
        | CancelRequested outcome -> cancelRequested outcome model
        | Dismiss ->
            if canDismiss model.Phase then
                { model with Phase = Idle; Rejection = None }, []
            else
                model, []

    let update (msg: Msg) (model: Model) : Model * Effect list =
        let newModel, effectList = step msg model
        reconcileSelection newModel, effectList
