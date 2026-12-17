namespace MUsbFormat.Infrastructure

open System
open Tmds.DBus.Protocol
open MUsbFormat.Domain

/// Traduce errores D-Bus a StepError. Nada aqui lanza.
module ErrorMap =

    let private containsBusy (message: string) : bool =
        message.Contains("busy", StringComparison.OrdinalIgnoreCase)

    /// Heuristica confirmada solo para Failed con busy; el resto de nombres no se ha provocado.
    /// DeviceGone usa nombres de memoria (UnknownObject, UnknownMethod), sin verificar.
    let ofReply (errorName: string) (errorMessage: string) : StepError =
        match errorName with
        | "org.freedesktop.UDisks2.Error.NotAuthorized"
        | "org.freedesktop.UDisks2.Error.NotAuthorizedCanObtain"
        | "org.freedesktop.PolicyKit.Error.NotAuthorized" -> NotAuthorized
        | "org.freedesktop.UDisks2.Error.NotAuthorizedDismissed" -> AuthDismissed
        | "org.freedesktop.UDisks2.Error.DeviceBusy" -> DeviceBusy
        | "org.freedesktop.UDisks2.Error.Failed" when containsBusy errorMessage -> DeviceBusy
        | "org.freedesktop.DBus.Error.UnknownObject"
        | "org.freedesktop.DBus.Error.UnknownMethod" -> DeviceGone
        | "org.freedesktop.UDisks2.Error.Cancelled" -> StepError.Cancelled
        | name -> StepError.Failed $"%s{name}: %s{errorMessage}"

    let rec private unwrap (ex: exn) : exn =
        match ex with
        | :? AggregateException as aggregate when aggregate.InnerExceptions.Count = 1 ->
            unwrap aggregate.InnerExceptions[0]
        | other -> other

    /// Nombre del error D-Bus si la excepcion es una respuesta de error.
    let errorNameOption (ex: exn) : string option =
        match unwrap ex with
        | :? DBusErrorReplyException as reply -> Option.ofObj reply.ErrorName
        | _ -> None

    let ofException (ex: exn) : StepError =
        match unwrap ex with
        | :? DBusErrorReplyException as reply ->
            ofReply
                (reply.ErrorName |> Option.ofObj |> Option.defaultValue "")
                (reply.ErrorMessage |> Option.ofObj |> Option.defaultValue "")
        | other -> StepError.Failed other.Message
