namespace MUsbFormat.Infrastructure

open System
open Tmds.DBus.Protocol
open MUsbFormat.Core

/// Lo que llega del bus a quien se suscribe.
type BusEvent =
    | Changed of DbusChange
    | BusFailed of ReadError

/// Lectura inicial y suscripcion a señales de UDisks2.
/// Regla de orden: la suscripcion y la lectura inicial deben usar la MISMA conexion.
/// El bus procesa los mensajes de una conexion en orden, asi que cuando UDisks atiende
/// GetManagedObjects las reglas ya estan instaladas.
module UDisksBus =

    let [<Literal>] private service: string = "org.freedesktop.UDisks2"
    let [<Literal>] private rootPath: string = "/org/freedesktop/UDisks2"
    let [<Literal>] private objectManagerInterface: string = "org.freedesktop.DBus.ObjectManager"
    let [<Literal>] private propertiesInterface: string = "org.freedesktop.DBus.Properties"

    let private describe (ex: exn) : ReadError = Unavailable ex.Message

    // Sin "use": MessageWriter es un ref struct y no confirmo que F# acepte use con el.
    let private managedObjectsCall (connection: DBusConnection) : MessageBuffer =
        let writer: MessageWriter = connection.GetMessageWriter()

        try
            writer.WriteMethodCallHeader(
                service,
                rootPath,
                objectManagerInterface,
                "GetManagedObjects",
                null,
                MessageFlags.None
            )
            writer.CreateMessage()
        finally
            writer.Dispose()

    let getManagedObjects (connection: DBusConnection) : Async<Result<RawObjects, ReadError>> =
        async {
            try
                let! result =
                    connection.CallMethodAsync(managedObjectsCall connection,
                                               DbusConvert.managedObjectsReader, null)
                    |> Async.AwaitTask

                return result
            with ex ->
                return Error (describe ex)
        }

    let private objectManagerRule () : MatchRule =

        MatchRule(
            Type = Nullable(MessageType.Signal),
            Sender = service,
            Interface = objectManagerInterface,
            Path = rootPath
        )

    let private propertiesRule () : MatchRule =

        MatchRule(
            Type = Nullable(MessageType.Signal),
            Sender = service,
            Interface = propertiesInterface,
            Member = "PropertiesChanged",
            PathNamespace = rootPath
        )

    let private observerFlags =
        ObserverFlags.EmitOnConnectionClosed
        ||| ObserverFlags.EmitOnConnectionFailed
        ||| ObserverFlags.EmitOnReaderFailed
        ||| ObserverFlags.EmitOnOwnerChanged

    let private watch (connection: DBusConnection) (rule: MatchRule) (onEvent: BusEvent -> unit) : Async<IDisposable> =

        // El handler no puede lanzar: si lanza, la conexion se desconecta.
        let handler (notification: Notification<Result<DbusChange, ReadError>>) : unit =
            try
                if notification.HasValue then
                    match notification.Value with
                    | Ok change -> onEvent (Changed change)
                    | Error err -> onEvent (BusFailed err)
                elif notification.IsCompletion then
                    match notification.Type with
                    | NotificationType.ObserverDisposed -> ()
                    | other -> onEvent (BusFailed (Unavailable $"Suscripcion D-Bus terminada: {other}"))
            with _ ->
                ()

        async {
            let! disposable =
                connection
                    .AddMatchAsync(
                        rule,
                        DbusConvert.signalReader,
                        Action<Notification<Result<DbusChange, ReadError>>>(handler),
                        false,
                        observerFlags,
                        null
                    )
                    .AsTask()
                |> Async.AwaitTask

            return disposable
        }

    let private getDisposableCombiner (disposables: IDisposable list) : IDisposable =
        {
            new IDisposable with
                member _.Dispose() =
                    disposables
                    |> List.iter _.Dispose()
        } : IDisposable

    let subscribe (connection: DBusConnection) (onEvent: BusEvent -> unit) : Async<Result<IDisposable, ReadError>> =
        async {
            try
                let! objectManager = watch connection (objectManagerRule ()) onEvent

                try
                    let! properties = watch connection (propertiesRule ()) onEvent
                    return Ok (getDisposableCombiner [ objectManager; properties ])
                with ex ->
                    objectManager.Dispose()
                    return Error (describe ex)
            with ex ->
                return Error (describe ex)
        }
