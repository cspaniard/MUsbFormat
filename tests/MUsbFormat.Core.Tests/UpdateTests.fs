namespace MUsbFormat.Core.Tests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.Core

module UpdateTests =

    open Fixtures

    /// Aplica los mensajes en orden y devuelve el modelo final y los efectos del ultimo.
    let private play (msgs: Msg list) (model: Model) : Model * Effect list =
        msgs |> List.fold (fun (m, _) msg -> Update.update msg m) (model, [])

    let private apply (msgs: Msg list) (model: Model) : Model = fst (play msgs model)

    let private loaded : Model = apply [ SnapshotLoaded (Ok mountedStick) ] Model.initial

    let private fillForm : Msg list =
        [ SelectDisk (Some (blk sdaPath))
          SetFs ExFat
          SetLabel "MYSTICK"
          SetLayout (PartitionTable Mbr)
          SetErase Quick ]

    let private confirming : Model = loaded |> apply (fillForm @ [ RequestConfirm ])

    let private label : Label =
        match Label.create ExFat "MYSTICK" with
        | Ok l -> l
        | Error _ -> failwith "etiqueta de prueba invalida"

    let private expectedSteps : Step list =
        [ Unmount (blk sda1Path)
          CreateTable (blk sdaPath, Mbr, Quick)
          CreatePartitionAndFormat (blk sdaPath, Mbr, ExFat, label) ]

    let private s1 = List.item 0 expectedSteps
    let private s2 = List.item 1 expectedSteps
    let private s3 = List.item 2 expectedSteps

    let private running : Model = apply [ ConfirmStart ] confirming

    let private stepsOf (model: Model) : Step list =
        match model.Phase with
        | Confirming plan -> Plan.steps plan
        | _ -> []

    let private progressOf (model: Model) : (Step list * Step * Step list) option =
        match model.Phase with
        | Running r -> Some (r.Done, r.CurrentStep, r.RemainingSteps)
        | _ -> None

    let private failureOf (model: Model) : (FormatError * Step list) option =
        match model.Phase with
        | Phase.Failed f -> Some (f.Reason, f.Completed)
        | _ -> None

    let private isFinished (model: Model) : bool =
        match model.Phase with
        | Finished _ -> true
        | _ -> false

    // --- Carga: suscribirse primero, acumular, aplicar el snapshot, reproducir ---

    [<Fact>]
    let ``SignalsReady pide el snapshot`` () =
        let model, effects = Update.update SignalsReady Model.initial
        test <@ effects = [ LoadSnapshot ] @>
        test <@ model.RawObjects = None @>

    [<Fact>]
    let ``los cambios previos al snapshot se acumulan sin tocar Raw`` () =
        let first = mountChange sda1Path [ "/a" ]
        let second = mountChange sda1Path [ "/b" ]
        let model = apply [ DbusChanged first; DbusChanged second ] Model.initial
        test <@ model.RawObjects = None @>
        test <@ model.PendingChanges = [ second; first ] @>

    [<Fact>]
    let ``el snapshot reproduce lo acumulado y converge aunque ya lo contenga`` () =
        let changes = [ mountChange sda1Path [ "/a" ]; mountChange sda1Path [] ]
        let expected = Raw.applyAll changes mountedStick
        // El snapshot ya refleja el primer cambio acumulado.
        let snapshot = Raw.applyAll (List.take 1 changes) mountedStick
        let model = apply ((changes |> List.map DbusChanged) @ [ SnapshotLoaded (Ok snapshot) ]) Model.initial
        test <@ model.RawObjects = Some expected @>
        test <@ model.PendingChanges = [] @>

    [<Fact>]
    let ``con Raw cargado los cambios se aplican al momento`` () =
        let change = mountChange sda1Path [ "/x" ]
        let model = apply [ DbusChanged change ] loaded
        test <@ model.RawObjects = Some (Raw.applyChange change mountedStick) @>
        test <@ model.PendingChanges = [] @>

    [<Fact>]
    let ``un snapshot con Raw ya cargado se ignora`` () =
        let model = apply [ SnapshotLoaded (Ok Map.empty) ] loaded
        test <@ model.RawObjects = Some mountedStick @>

    [<Fact>]
    let ``fallo al cargar guarda el error y RetryLoad vuelve a pedir`` () =
        let failed = apply [ SnapshotLoaded (Error (Unavailable "sin bus")) ] Model.initial
        test <@ failed.LoadError = Some (Unavailable "sin bus") @>
        let retried, effects = Update.update RetryLoad failed
        test <@ retried.LoadError = None @>
        test <@ effects = [ LoadSnapshot ] @>

    // --- Formulario y plan ---

    [<Fact>]
    let ``el formulario solo se edita en Idle`` () =
        test <@ (apply [ SetLabel "NUEVA" ] loaded).Form.FormLabel = "NUEVA" @>
        test <@ (apply [ SetLabel "OTRA" ] confirming).Form = confirming.Form @>

    [<Fact>]
    let ``RequestConfirm con datos validos prepara el plan`` () =
        test <@ stepsOf confirming = expectedSteps @>
        test <@ confirming.Rejection = None @>

    [<Fact>]
    let ``SingleFilesystem planifica desmontar y formatear el disco entero`` () =
        let model = loaded |> apply (fillForm @ [ SetLayout SingleFilesystem; RequestConfirm ])
        test <@ stepsOf model = [ Unmount (blk sda1Path); FormatWhole (blk sdaPath, ExFat, label, Quick) ] @>

    [<Fact>]
    let ``etiqueta invalida rechaza sin plan`` () =
        let model = loaded |> apply (fillForm @ [ SetFs Fat32; SetLabel "A*B"; RequestConfirm ])
        test <@ model.Phase = Idle @>
        test <@ model.Rejection = Some (InvalidRequest [ InvalidLabel [ ForbiddenChars [ '*' ] ] ]) @>

    [<Fact>]
    let ``un montaje protegido hace el disco no elegible`` () =
        let model =
            loaded
            |> apply [ DbusChanged (mountChange sda1Path [ "/home/dsanroma/usb" ]) ]
            |> apply (fillForm @ [ RequestConfirm ])
        test <@ model.Rejection = Some (NotEligible [ ProtectedMount "/home/dsanroma/usb" ]) @>

    [<Fact>]
    let ``disco desaparecido antes de pedir confirmacion no abre la confirmacion`` () =
        let model =
            loaded
            |> apply [ DbusChanged (InterfacesRemoved (sdaPath, [ blockIface; tableIface ])) ]
            |> apply (fillForm @ [ RequestConfirm ])

        test <@ model.Selection = None @>
        test <@ model.Rejection = None @>
        test <@ match model.Phase with Idle -> true | _ -> false @>

    [<Fact>]
    let ``disco desaparecido entre confirmar y empezar falla por Stale`` () =
        let model =
            loaded
            |> apply (fillForm @ [ RequestConfirm ])
            |> apply [ DbusChanged (InterfacesRemoved (sdaPath, [ blockIface; tableIface ])); ConfirmStart ]

        test <@ match model.Phase with
                | Phase.Failed failure -> failure.Reason = Stale DiskGone
                | _ -> false @>

    [<Fact>]
    let ``RequestConfirm sin ningun pen no hace nada`` () =
        let empty =
            loaded |> apply [ DbusChanged (InterfacesRemoved (sdaPath, [ blockIface; tableIface ])) ]

        let model, effects = Update.update RequestConfirm empty
        test <@ model = empty @>
        test <@ effects = [] @>

    [<Fact>]
    let ``RequestConfirm con un unico pen lo autoselecciona`` () =
        let model = loaded |> apply (fillForm @ [ RequestConfirm ])
        test <@ match model.Phase with Confirming _ -> true | _ -> false @>

    [<Fact>]
    let ``CancelConfirm vuelve a Idle`` () =
        test <@ (apply [ CancelConfirm ] confirming).Phase = Idle @>

    // --- Arranque: revalidacion contra el Raw actual ---

    [<Fact>]
    let ``ConfirmStart arranca el primer paso`` () =
        let model, effects = Update.update ConfirmStart confirming
        test <@ effects = [ RunStep s1 ] @>
        test <@ progressOf model = Some ([], s1, [ s2; s3 ]) @>

    [<Fact>]
    let ``ConfirmStart revalida con el Raw actual: montaje cambiado`` () =
        let changed = apply [ DbusChanged (mountChange sda1Path [ "/otro" ]) ] confirming
        let model, effects = Update.update ConfirmStart changed
        test <@ effects = [] @>
        test <@ failureOf model = Some (Stale ContentsChanged, []) @>

    [<Fact>]
    let ``ConfirmStart revalida con el Raw actual: disco desenchufado`` () =
        let gone = apply [ DbusChanged (InterfacesRemoved (sdaPath, [ blockIface; tableIface ])) ] confirming
        let model, effects = Update.update ConfirmStart gone
        test <@ effects = [] @>
        test <@ failureOf model = Some (Stale DiskGone, []) @>

    // --- Ejecucion ---

    [<Fact>]
    let ``un paso correcto avanza al siguiente`` () =
        let model, effects = Update.update (StepFinished (s1, Ok ())) running
        test <@ progressOf model = Some ([ s1 ], s2, [ s3 ]) @>
        test <@ effects = [ RunStep s2 ] @>

    [<Fact>]
    let ``el ultimo paso correcto termina`` () =
        let model, effects =
            play [ StepFinished (s1, Ok ()); StepFinished (s2, Ok ()); StepFinished (s3, Ok ()) ] running
        test <@ isFinished model @>
        test <@ effects = [] @>

    [<Fact>]
    let ``un paso fallido detiene el plan y recuerda lo completado`` () =
        let model, effects = Update.update (StepFinished (s1, Error DeviceBusy)) running
        test <@ effects = [] @>
        test <@ failureOf model = Some (StepFailed (s1, DeviceBusy), []) @>

        let later = apply [ StepFinished (s1, Ok ()); StepFinished (s2, Error (StepError.Failed "boom")) ] running
        test <@ failureOf later = Some (StepFailed (s2, StepError.Failed "boom"), [ s1 ]) @>

    [<Fact>]
    let ``el resultado de un paso que no es el actual se ignora`` () =
        let model, effects = Update.update (StepFinished (s3, Ok ())) running
        test <@ model = running @>
        test <@ effects = [] @>

    [<Fact>]
    let ``durante Running se ignoran formulario, confirmaciones y Dismiss`` () =
        for msg in [ SetLabel "X"; SelectDisk None; RequestConfirm; ConfirmStart; CancelConfirm; Dismiss ] do
            let model, effects = Update.update msg running
            test <@ model = running @>
            test <@ effects = [] @>

    [<Fact>]
    let ``durante Running las senales siguen actualizando Raw sin tocar la fase`` () =
        let change = mountChange sda1Path [ "/otro" ]
        let model = apply [ DbusChanged change ] running
        test <@ model.Phase = running.Phase @>
        test <@ model.RawObjects = Some (Raw.applyChange change mountedStick) @>

    [<Fact>]
    let ``Dismiss devuelve a Idle desde Finished y desde Failed`` () =
        let finished = apply [ StepFinished (s1, Ok ()); StepFinished (s2, Ok ()); StepFinished (s3, Ok ()) ] running
        let failed = apply [ StepFinished (s1, Error DeviceGone) ] running
        test <@ (apply [ Dismiss ] finished).Phase = Idle @>
        test <@ (apply [ Dismiss ] failed).Phase = Idle @>

    [<Fact>]
    let ``solo se puede cerrar la ventana fuera de Running`` () =
        let finished = apply [ StepFinished (s1, Ok ()); StepFinished (s2, Ok ()); StepFinished (s3, Ok ()) ] running
        let failed = apply [ StepFinished (s1, Error DeviceGone) ] running
        test <@ not (Model.canClose running) @>
        test <@ Model.canClose loaded @>
        test <@ Model.canClose confirming @>
        test <@ Model.canClose finished @>
        test <@ Model.canClose failed @>

    /// Hace el papel del interprete: ejecuta cada RunStep con exito y realimenta update.
    [<Fact>]
    let ``ejecucion completa: los pasos salen en el orden del plan`` () =
        let rec drain (model: Model) (effects: Effect list) (executed: Step list) : Model * Step list =
            match effects with
            | [] -> model, List.rev executed
            | RunStep step :: rest ->
                let next, more = Update.update (StepFinished (step, Ok ())) model
                drain next (rest @ more) (step :: executed)
            | LoadSnapshot :: rest -> drain model rest executed
            | CancelJob _ :: rest -> drain model rest executed

        let started, effects = Update.update ConfirmStart confirming
        let finished, executed = drain started effects []
        test <@ executed = expectedSteps @>
        test <@ isFinished finished @>
