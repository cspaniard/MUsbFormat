namespace MUsbFormat.App

open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open MUsbFormat.Domain
open MUsbFormat.Core

/// TEMPORAL: vista de depuracion. En el paso 6 se sustituye por MUsbFormat.UI.View.view.
module DebugView =

    let private contentsText (contents: Contents) : string =
        match contents with
        | Blank -> "en blanco"
        | Superfloppy fs -> $"""sin tabla: {$"%A{fs.Kind}"} '%s{fs.FsLabel}'"""
        | Partitioned partitions -> $"tabla con %d{List.length partitions} particiones"

    let private diskText (disk: Disk) : string =
        $"""%s{BlockId.value disk.Block}  [{$"%A{disk.Bus}"},  """ +
        $".1f{float (Bytes.value disk.Identity.Size) / 1073741824.0} GiB]  %s{contentsText disk.Contents}"

    let private phaseText (phase: Phase) : string =
        match phase with
        | Idle -> "Idle"
        | Confirming plan -> $"Confirmando: %A{Plan.steps plan}"
        | Running run ->
            $"""Ejecutando {$"%A{run.CurrentStep}"} (hechos %d{List.length run.Done}, pendientes %d{List.length run.
                                                                                                                    RemainingSteps
            })"""
        | Finished _ -> "Terminado"
        | Phase.Failed failure ->
            $"""Fallo: {$"%A{failure.Reason}"} (completados %d{List.length failure.Completed})"""

    let private action (text: string) (dispatch: Msg -> unit) (msg: Msg) : IView =
        Button.create [ Button.content text; Button.onClick (fun _ -> dispatch msg) ]

    let view (model: Model) (dispatch: Msg -> unit) : IView =
        let disks =
            match Model.snapshot model with
            | Some snapshot -> snapshot.Disks
            | None -> []

        let status =
            match model.RawObjects, model.LoadError with
            | _, Some problem -> $"Error de carga: %A{problem}"
            | None, None -> "Cargando..."
            | Some _, None -> $"%d{List.length disks} discos"

        StackPanel.create [
            StackPanel.margin 12.0
            StackPanel.spacing 6.0
            StackPanel.children [
                TextBlock.create [ TextBlock.text status ]

                for disk in disks do
                    action (diskText disk) dispatch (SelectDisk (Some disk.Block))

                TextBlock.create [ TextBlock.text $"Seleccion: %A{model.Selection |> Option.map BlockId.value}" ]
                TextBlock.create [ TextBlock.text $"Formulario: %A{model.Form}" ]

                StackPanel.create [
                    StackPanel.orientation Avalonia.Layout.Orientation.Horizontal
                    StackPanel.spacing 6.0
                    StackPanel.children [
                        for fs in FsKind.all do
                            action $"%A{fs}" dispatch (SetFs fs)
                        action "Un solo FS" dispatch (SetLayout SingleFilesystem)
                        action "MBR" dispatch (SetLayout (PartitionTable Mbr))
                        action "GPT" dispatch (SetLayout (PartitionTable Gpt))
                        action "Rapido" dispatch (SetErase Quick)
                        action "Ceros" dispatch (SetErase ZeroFill)
                    ]
                ]

                TextBox.create [
                    TextBox.text model.Form.FormLabel
                    TextBox.onTextChanged (fun text -> dispatch (SetLabel text))
                ]

                TextBlock.create [ TextBlock.text $"Rechazo: %A{model.Rejection}" ]
                TextBlock.create [ TextBlock.text (phaseText model.Phase) ]

                StackPanel.create [
                    StackPanel.orientation Avalonia.Layout.Orientation.Horizontal
                    StackPanel.spacing 6.0
                    StackPanel.children [
                        action "Pedir confirmacion" dispatch RequestConfirm
                        action "Cancelar" dispatch CancelConfirm
                        action "Empezar" dispatch ConfirmStart
                        action "Cerrar aviso" dispatch Dismiss
                    ]
                ]
            ]
        ]
