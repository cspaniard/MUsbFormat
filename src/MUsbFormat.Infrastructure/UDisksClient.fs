namespace MUsbFormat.Infrastructure

open System
open System.Collections.Generic
open Tmds.DBus.Protocol
open MUsbFormat.Domain
open MUsbFormat.Core

/// Traduce cada Step a una llamada real. Las partes puras (tipos, opciones) son publicas para poder probarlas.
module UDisksCalls =

    let private service = "org.freedesktop.UDisks2"
    let private blockIface = "org.freedesktop.UDisks2.Block"
    let private tableIface = "org.freedesktop.UDisks2.PartitionTable"
    let private filesystemIface = "org.freedesktop.UDisks2.Filesystem"
    let private notMounted = "org.freedesktop.UDisks2.Error.NotMounted"
    let private jobIface = "org.freedesktop.UDisks2.Job"
    let private alreadyCancelled = "org.freedesktop.UDisks2.Error.AlreadyCancelled"

    let fsType (fs: FsKind) : string =
        match fs with
        | Fat32 -> "vfat"
        | ExFat -> "exfat"
        | Ntfs -> "ntfs"
        | Ext4 -> "ext4"

    let tableType (table: TableType) : string =
        match table with
        | Mbr -> "dos"
        | Gpt -> "gpt"

    /// Fat32 en MBR usa 0x0c (no probado: tu prueba real uso 0x07 con vfat); el GUID de Microsoft Basic Data no esta verificado.
    let partitionType (table: TableType) (fs: FsKind) : string =
        match table, fs with
        | Mbr, Fat32 -> "0x0c"
        | Mbr, (ExFat | Ntfs) -> "0x07"
        | Mbr, Ext4 -> "0x83"
        | Gpt, (Fat32 | ExFat | Ntfs) -> "ebd0a0a2-b9e5-4433-87c0-68b6b72699c7"
        | Gpt, Ext4 -> "0fc63daf-8483-4772-8e79-3d69d8477de4"

    /// Una etiqueta vacia no se envia (sin verificar si UDisks la acepta vacia). take-ownership solo en ext4.
    let formatOptions (fs: FsKind) (label: Label) : (string * VariantValue) list =
        [ match Label.text label with
          | "" -> ()
          | text -> yield "label", VariantValue.String text
          if fs = Ext4 then
              yield "take-ownership", VariantValue.Bool true ]

    let eraseOptions (erase: EraseMode) : (string * VariantValue) list =
        match erase with
        | Quick -> []
        | ZeroFill -> [ "erase", VariantValue.String "zero" ]

    let private toDictionary (items: (string * VariantValue) list) : Dictionary<string, VariantValue> =
        let dictionary = Dictionary<string, VariantValue>()

        for key, value in items do
            dictionary[key] <- value

        dictionary

    // MessageWriter es un ref struct: cada llamada tiene su constructor propio, sin lambdas.

    let private formatMessage (connection: DBusConnection) (block: string) (kind: string)
                              (options: Dictionary<string, VariantValue>)
        : MessageBuffer =

        let writer = connection.GetMessageWriter()

        try
            writer.WriteMethodCallHeader(service, block, blockIface, "Format", "sa{sv}", MessageFlags.None)
            writer.WriteString(kind)
            writer.WriteDictionary(options)
            writer.CreateMessage()
        finally
            writer.Dispose()

    let private unmountMessage (connection: DBusConnection) (block: string) : MessageBuffer =
        let writer = connection.GetMessageWriter()

        try
            writer.WriteMethodCallHeader(service, block, filesystemIface, "Unmount", "a{sv}", MessageFlags.None)
            writer.WriteDictionary(Dictionary<string, VariantValue>())
            writer.CreateMessage()
        finally
            writer.Dispose()

    /// (t offset, t size, s type, s name, a{sv} options, s format_type, a{sv} format_options), con offset y tamano 0.
    let private createPartitionMessage (connection: DBusConnection) (disk: string)
                                       (partition: string) (kind: string)
                                       (options: Dictionary<string, VariantValue>)
        : MessageBuffer =

        let writer = connection.GetMessageWriter()

        try
            writer.WriteMethodCallHeader(service, disk, tableIface, "CreatePartitionAndFormat", "ttssa{sv}sa{sv}", MessageFlags.None)
            writer.WriteUInt64(0UL)
            writer.WriteUInt64(0UL)
            writer.WriteString(partition)
            writer.WriteString("")
            writer.WriteDictionary(Dictionary<string, VariantValue>())
            writer.WriteString(kind)
            writer.WriteDictionary(options)
            writer.CreateMessage()
        finally
            writer.Dispose()

    /// build corre dentro del try: construir el mensaje tampoco debe lanzar.
    let private invoke (connection: DBusConnection) (toleratedErrors: string list)
                       (build: unit -> MessageBuffer)
        : Async<Result<unit, StepError>> =

        async {
            try
                do! connection.CallMethodAsync(build ()) |> Async.AwaitTask
                return Ok ()
            with ex ->
                match ErrorMap.errorName ex with
                | Some error when toleratedErrors |> List.contains error -> return Ok ()
                | _ -> return Error (ErrorMap.ofException ex)
        }

    let private run (connection: DBusConnection) (step: Step) : Async<Result<unit, StepError>> =
        match step with
        | Unmount block ->
            // Desmontar algo ya desmontado no da error.
            invoke connection [ notMounted ] (fun () -> unmountMessage connection (BlockId.value block))
        | CreateTable (disk, table, erase) ->
            invoke connection [] (fun () ->
                formatMessage connection (BlockId.value disk) (tableType table) (toDictionary (eraseOptions erase)))
        | FormatWhole (disk, fs, label, erase) ->
            invoke connection [] (fun () ->
                formatMessage connection (BlockId.value disk) (fsType fs)
                              (toDictionary (formatOptions fs label @ eraseOptions erase)))
        | CreatePartitionAndFormat (disk, table, fs, label) ->
            invoke connection [] (fun () ->
                createPartitionMessage connection (BlockId.value disk) (partitionType table fs)
                                       (fsType fs) (toDictionary (formatOptions fs label)))

    /// Un object path invalido en la cabecera hace que el bus cierre la conexion (visto con la ruta "sda"),
    /// y con ella la suscripcion. Se rechaza antes de enviar.
    let isValidObjectPath (path: string) : bool =
        path = "/"
        || (path.StartsWith "/"
            && not (path.EndsWith "/")
            && path.Substring(1).Split '/'
               |> Seq.forall (fun element ->
                   element <> "" && element |> Seq.forall (fun c -> Char.IsAsciiLetterOrDigit c || c = '_')))

    let private blockOf (step: Step) : BlockId =
        match step with
        | Unmount block -> block
        | CreateTable (block, _, _) -> block
        | FormatWhole (block, _, _, _) -> block
        | CreatePartitionAndFormat (block, _, _, _) -> block

    let private cancelMessage (connection: DBusConnection) (job: string) : MessageBuffer =
        let writer = connection.GetMessageWriter()

        try
            writer.WriteMethodCallHeader(service, job, jobIface, "Cancel", "a{sv}", MessageFlags.None)
            writer.WriteDictionary(Dictionary<string, VariantValue>())
            writer.CreateMessage()
        finally
            writer.Dispose()

    /// Pide cancelar un Job. Cancelar uno ya cancelado cumple el objetivo.
    let cancelJob (connection: DBusConnection) (jobPath: string) : Async<Result<unit, StepError>> =

        if isValidObjectPath jobPath then
            invoke connection [ alreadyCancelled ] (fun () -> cancelMessage connection jobPath)
        else
            async { return Error (StepError.Failed $"Ruta de objeto invalida: %s{jobPath}") }

    let execute (connection: DBusConnection) (step: Step) : Async<Result<unit, StepError>> =

        let path = BlockId.value (blockOf step)

        if isValidObjectPath path then
            run connection step
        else
            async { return Error (StepError.Failed $"Ruta de objeto invalida: %s{path}") }

type UDisksClient(connection: DBusConnection) =
    interface IUDisksClient with
        member _.GetManagedObjects(): Async<Result<RawObjects,ReadError>> = UDisksBus.getManagedObjects connection
        member _.Execute(step: Step): Async<Result<unit,StepError>> = UDisksCalls.execute connection step
        member _.CancelJob(jobPath: string) : Async<Result<unit, StepError>> = UDisksCalls.cancelJob connection jobPath
