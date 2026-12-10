namespace MUsbFormat.UI

open System
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open MUsbFormat.Domain
open MUsbFormat.Core

module View =

    let private pensWithReasons (model: Model) : (Disk * Ineligible list) list =
        Model.penDrives model
        |> List.map (fun disk ->
            match Eligibility.check disk with
            | Ok _ -> disk, []
            | Error problems -> disk, problems)

    // Desfase local en el instante dado (no lee el reloj; evita desbordar con valores absurdos).
    let private offsetAt (micros: uint64) : TimeSpan =
        let millis = micros / 1000UL

        if millis > 253402300799999UL then
            TimeSpan.Zero
        else
            TimeZoneInfo.Local.GetUtcOffset (DateTimeOffset.FromUnixTimeMilliseconds (int64 millis))

    let private bullets (lines: string list) : IView list =
        lines |> List.map (fun line -> Components.body ("• " + line))

    let private banners (model: Model) (dispatch: Msg -> unit) : IView list =
        match model.LoadError with
        | None -> []
        | Some error ->
            let detail =
                match Texts.readErrorDetail error with
                | Some text -> [ Components.detailBox text ]
                | None -> []

            let retry =
                match model.RawObjects with
                | None -> [ Components.button Texts.Captions.retry true (fun () -> dispatch RetryLoad) ]
                | Some _ -> []

            List.concat [
                [ Components.errorText (Texts.readError error) ]
                detail
                retry
                (match model.RawObjects with
                 | Some _ -> [ Components.note Texts.Captions.connectionLost ]
                 | None -> [])
            ]

    let private penSelector (model: Model) (dispatch: Msg -> unit) : IView =
        let choices =
            pensWithReasons model
            |> List.map (fun (disk, problems) ->
                Components.choice (Texts.penOption disk problems) (List.isEmpty problems) disk.Block)

        Components.choiceBox
            Texts.Captions.choosePen
            true
            choices
            (Model.effectiveSelection model)
            (fun block -> dispatch (SelectDisk (Some block)))

    let private idleView (model: Model) (dispatch: Msg -> unit) : IView list =
        let snapshot = Model.snapshot model
        let candidates = pensWithReasons model
        let selected = Model.effectiveSelection model

        let selectedPen =
            selected
            |> Option.bind (fun block -> candidates |> List.tryFind (fun (disk, _) -> disk.Block = block))

        let labelProblems = Texts.labelProblems model.Form.FormFs model.Form.FormLabel

        let supported (fs: FsKind) : bool =
            match snapshot with
            | Some current -> Capabilities.supports fs current.Caps
            | None -> false

        let canRequest =
            match selectedPen with
            | Some (_, []) -> List.isEmpty labelProblems && supported model.Form.FormFs
            | _ -> false

        let penInfo : IView list =
            match selectedPen with
            | Some (disk, problems) ->
                List.concat [
                    [ Components.card (Components.caption Texts.Captions.currentContents
                                       :: bullets (Texts.contentLines disk.Contents)) ]
                    (if List.isEmpty problems then
                         []
                     else
                         [ Components.errorText (problems |> List.map Texts.ineligible |> String.concat " ") ])
                ]
            | None ->
                match candidates with
                | [] -> [ Components.note Texts.Captions.noPen ]
                | [ _ ] -> []
                | _ -> [ Components.note Texts.Captions.severalPens ]

        let fsBox =
            Components.choiceBox
                "" true
                (FsKind.all |> List.map (fun fs -> Components.choice (Texts.fsName fs) (supported fs) fs))
                (Some model.Form.FormFs)
                (fun fs -> dispatch (SetFs fs))

        let tableBox =
            Components.choiceBox
                "" true
                ([ Gpt; Mbr ] |> List.map (fun table -> Components.choice (Texts.tableName table) true table))
                (match model.Form.FormLayout with
                 | PartitionTable table -> Some table
                 | SingleFilesystem -> None)
                (fun table -> dispatch (SetLayout (PartitionTable table)))

        let eraseBox =
            Components.choiceBox
                "" true
                ([ Quick; ZeroFill ] |> List.map (fun mode -> Components.choice (Texts.eraseName mode) true mode))
                (Some model.Form.FormErase)
                (fun mode -> dispatch (SetErase mode))

        let labelBox =
            TextBox.create [
                TextBox.text model.Form.FormLabel
                TextBox.placeHolderText Texts.Captions.labelHint
                TextBox.onTextChanged (fun text -> dispatch (SetLabel text))
            ]

        let rejection : IView list =
            match model.Rejection with
            | None -> []
            | Some problem ->
                List.concat [
                    [ Components.errorText (Texts.formatError problem) ]
                    (match Texts.formatErrorDetail problem with
                     | Some text -> [ Components.detailBox text ]
                     | None -> [])
                ]

        List.concat [
            [ Components.heading Texts.Captions.appHeading ]
            banners model dispatch
            (if snapshot.IsNone && model.LoadError.IsNone then
                 [
                     Components.note Texts.Captions.loading
                     Components.progressBar None
                 ]
             else
                 List.concat [
                     [ Components.field Texts.Captions.penDrive (penSelector model dispatch) ]
                     penInfo
                     [ Components.field Texts.Captions.filesystem fsBox
                       Components.field Texts.Captions.partitioning tableBox
                       Components.field Texts.Captions.erase eraseBox ]
                     (if model.Form.FormErase = ZeroFill then [ Components.note Texts.Captions.eraseNote ] else [])
                     [ Components.field Texts.Captions.volumeLabel labelBox ]
                     (labelProblems |> List.map Components.errorText)
                     rejection
                     [ Components.buttonRow [
                       Components.button Texts.Captions.formatButton canRequest (fun () -> dispatch RequestConfirm)
                       ] ]
                 ])
        ]

    let private confirmView (plan: Plan) (dispatch: Msg -> unit) : IView list =
        let disk = Plan.target plan

        List.concat [
            [ Components.heading Texts.Captions.confirmTitle
              Components.card (Components.caption Texts.Captions.willErase
                               :: Components.body (Texts.diskLabel disk)
                               :: bullets (Texts.contentLines disk.Contents))
              Components.card (Components.caption Texts.Captions.result :: bullets (Texts.planSummary plan))
              Components.card (Components.caption Texts.Captions.stepsTitle
                               :: bullets (Plan.steps plan |> List.map Texts.step)) ]
            (if FormatRequest.getEraseMode (Plan.request plan) = ZeroFill
             then [ Components.note Texts.Captions.eraseNote ]
             else [])
            [ Components.buttonRow [
                  Components.button Texts.Captions.cancel true (fun () -> dispatch CancelConfirm)
                  Components.dangerButton Texts.Captions.startButton (fun () -> dispatch ConfirmStart)
              ] ]
        ]

    let private runningView (model: Model) (run: RunState) (dispatch: Msg -> unit) : IView list =
        let job = Model.runningJob model
        let fraction = job |> Option.bind (fun (info: JobInfo) -> info.JobFraction)

        let parts : string list =
            List.concat [
                (fraction |> Option.map Texts.percent |> Option.toList)
                (job
                 |> Option.bind (fun (info: JobInfo) -> info.JobBytesPerSecond)
                 |> Option.map Texts.rate
                 |> Option.toList)
                (job
                 |> Option.bind (fun (info: JobInfo) -> info.JobEndsAtMicros)
                 |> Option.bind (fun micros -> Texts.endsAt (offsetAt micros) micros)
                 |> Option.map (fun text -> "Fin estimado: " + text)
                 |> Option.toList)
            ]

        let rows =
            List.concat [
                run.Done |> List.map (fun s -> Components.stepRow StepDone (Texts.step s))
                [ Components.stepRow StepCurrent (Texts.step run.CurrentStep) ]
                run.RemainingSteps |> List.map (fun s -> Components.stepRow StepPending (Texts.step s))
            ]

        let cancelControls : IView list =
            match run.Cancelling, job with
            | true, _ ->
                [ Components.button Texts.Captions.cancelling false ignore
                  Components.note Texts.Captions.cancellingNote ]
            | false, Some info when info.JobCancelable ->
                [ Components.button Texts.Captions.cancelFormat true (fun () -> dispatch CancelRun) ]
            | _ -> []

        List.concat [
            [ Components.heading Texts.Captions.runningTitle
              Components.body (Texts.diskLabel (Plan.target run.RunPlan))
              Components.card rows
              Components.progressBar fraction
              Components.note (String.concat "  ·  " parts) ]
            cancelControls
            [ Components.errorText Texts.Captions.doNotClose ]
        ]

    let private finishedView (plan: Plan) (dispatch: Msg -> unit) : IView list =
        [ Components.heading Texts.Captions.finishedTitle
          Components.body (Texts.diskLabel (Plan.target plan))
          Components.card (bullets (Texts.planSummary plan))
          Components.buttonRow [ Components.button Texts.Captions.accept true (fun () -> dispatch Dismiss) ] ]

    let private failedView (failure: FailureInfo) (dispatch: Msg -> unit) : IView list =
        List.concat [
            [ Components.heading (if Texts.isCancelled failure.Reason
                                  then Texts.Captions.cancelledTitle
                                  else Texts.Captions.failedTitle)
              Components.errorText (Texts.formatError failure.Reason) ]
            (match Texts.formatErrorDetail failure.Reason with
             | Some text -> [ Components.caption Texts.Captions.technicalDetail; Components.detailBox text ]
             | None -> [])
            [ Components.body (Texts.failureNote failure.Reason) ]
            (if List.isEmpty failure.Completed then
                 []
             else
                 [ Components.card (Components.caption Texts.Captions.completedSteps
                                    :: bullets (failure.Completed |> List.map Texts.step)) ])
            [ Components.buttonRow [ Components.button Texts.Captions.accept true (fun () -> dispatch Dismiss) ] ]
        ]

    let view (model: Model) (dispatch: Msg -> unit) : IView =

        let content : IView list =
            match model.Phase with
            | Idle -> idleView model dispatch
            | Confirming plan -> confirmView plan dispatch
            | Running run -> List.append (banners model dispatch) (runningView model run dispatch)
            | Finished plan -> finishedView plan dispatch
            | Phase.Failed failure -> failedView failure dispatch

        ScrollViewer.create [
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.fontSize 18.0
                    StackPanel.margin 20.0
                    StackPanel.spacing 12.0
                    StackPanel.children content
                ]
            )
        ]
