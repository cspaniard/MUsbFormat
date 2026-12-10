namespace MUsbFormat.App

open Elmish
open Avalonia.FuncUI.Hosts
open Avalonia.FuncUI.Elmish
open Tmds.DBus.Protocol
open MUsbFormat.Core
open MUsbFormat.Infrastructure

/// Una unica DBusConnection para el cliente y para la suscripcion: el bus procesa los mensajes
/// de una conexion en orden, y de ahi sale la garantia de la carrera snapshot/senales.
type MainWindow(connection: DBusConnection) as this =
    inherit HostWindow()

    let client: IUDisksClient = UDisksClient(connection) :> IUDisksClient
    let mutable latestModel: Model = Model.initial

    do
        base.Title <- "Formateador de Pen Drives"
        base.Width <- 700.0
        base.Height <- 640.0

        // Guarda el ultimo modelo para decidir si se puede cerrar la ventana.
        let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
            let newModel, effectList = Update.update msg model
            latestModel <- newModel

            newModel, Cmd.batch (effectList |> List.map (Interpreter.run client))

        this.Closing.Add(fun args -> if not (Model.canClose latestModel) then args.Cancel <- true)

        Elmish.Program.mkProgram (fun () -> Model.initial, Cmd.none) update MUsbFormat.UI.View.view
        |> Program.withSubscription (Subscriptions.udisks connection)
        |> Program.withErrorHandler (fun (message, ex) -> eprintfn $"Elmish: %s{message}: {ex}")
        |> Program.withHost this
        |> Program.runWithAvaloniaSyncDispatch ()
