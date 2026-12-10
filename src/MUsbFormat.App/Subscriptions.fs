namespace MUsbFormat.App

open System
open Elmish
open Tmds.DBus.Protocol
open MUsbFormat.Core
open MUsbFormat.Infrastructure

module Subscriptions =

    /// La suscripcion se establece de forma asincrona. Si Elmish la desecha antes de que termine,
    /// se libera en cuanto este lista.
    type private Handle() =
        let gate = obj ()
        let mutable disposed = false
        let mutable inner : IDisposable option = None

        member _.IsDisposed : bool = lock gate (fun () -> disposed)

        member _.Attach(subscription: IDisposable) : unit =
            lock gate (
                fun () ->
                    if disposed
                    then subscription.Dispose()
                    else inner <- Some subscription
                )

        interface IDisposable with
            member _.Dispose() =
                lock gate (
                    fun () ->
                        disposed <- true
                        inner |> Option.iter _.Dispose()
                        inner <- None
                )

    let private start (connection: DBusConnection) (dispatch: Msg -> unit) : IDisposable =
        let handle = new Handle()

        let onEvent (event: BusEvent) : unit =
            match event with
            | Changed dbusChange -> dispatch (DbusChanged dbusChange)
            | BusFailed readError -> dispatch (SignalsFailed readError)

        async {
            match! UDisksBus.subscribe connection onEvent with
            | Ok subscription ->
                handle.Attach subscription

                // SignalsReady solo cuando AddMatch ha terminado: ver UDisksBus.subscribe.
                if not handle.IsDisposed then
                    dispatch SignalsReady
            | Error readError -> dispatch (SignalsFailed readError)
        }
        |> Async.Start

        handle :> IDisposable

    /// Id fijo: Elmish la arranca una vez. Debe usarse la misma conexion que el cliente.
    let udisks (connection: DBusConnection) (_model: Model) : Sub<Msg> =
        [ [ "udisks" ], start connection ]
