namespace MUsbFormat.UI

open System
open System.Globalization
open MUsbFormat.Domain

/// Textos en espanol para la interfaz. Puro: no depende de Avalonia.
module Texts =

    /// Coma decimal fija, independiente de la cultura del sistema.
    let private numberFormat =
        let format = NumberFormatInfo()
        format.NumberDecimalSeparator <- ","
        format

    /// Unidades binarias (KiB, MiB, GiB, TiB) con un decimal.
    let size (bytes: Bytes) : string =
        let count = Bytes.value bytes
        let units = [| "KiB"; "MiB"; "GiB"; "TiB" |]

        let rec scale (value: float) (index: int) : float * int =
            if value >= 1024.0 && index < units.Length - 1
            then scale (value / 1024.0) (index + 1)
            else value, index

        if count < 1024UL then
            $"%d{count} B"
        else
            let value, index = scale (float count / 1024.0) 0
            let number = value.ToString("0.0", numberFormat)
            $"{number} {units[index]}"

    let fsName (fs: FsKind) : string =
        match fs with
        | Fat32 -> "FAT32"
        | ExFat -> "exFAT"
        | Ntfs -> "NTFS"
        | Ext4 -> "ext4"

    let tableName (table: TableType) : string =
        match table with
        | Mbr -> "MBR"
        | Gpt -> "GPT"

    let eraseName (erase: EraseMode) : string =
        match erase with
        | Quick -> "Borrado rápido"
        | ZeroFill -> "Sobrescribir con ceros (lento)"

    /// Unrecognized vacio es el estado intermedio de UDisks mientras acaba mkfs.
    let fsTypeName (fsType: FsType) : string =
        match fsType with
        | Known fsKind -> fsName fsKind
        | Unrecognized "" -> "sin formato"
        | Unrecognized name -> name

    let fsInfo (info: FsInfo) : string =
        if String.IsNullOrWhiteSpace info.FsLabel
        then fsTypeName info.Kind
        else $"{fsTypeName info.Kind} «{info.FsLabel}»"

    let diskName (disk: Disk) : string =

        let identity = disk.Identity

        let deviceInfo =
            [ identity.Vendor; identity.Model ]
            |> List.map _.Trim()
            |> List.filter (fun part -> part <> "")
            |> String.concat " "

        let displayDeviceInfo = if deviceInfo = ""
                                then "Dispositivo USB"
                                else deviceInfo

        $"{displayDeviceInfo} ({size identity.Size})"

    /// Nombre de dispositivo derivado del object path (block_devices/sda da /dev/sda).
    let deviceName (disk: Disk) : string =
        let path = BlockId.value disk.Block
        "/dev/" + path.Substring (path.LastIndexOf '/' + 1)

    /// Etiquetas de volumen no vacias del disco, sin repetir.
    let volumeLabels (disk: Disk) : string list =
        Disk.fsInfos disk
        |> List.map (fun info -> info.FsLabel.Trim ())
        |> List.filter (fun text -> text <> "")
        |> List.distinct

    /// Nombre, etiquetas si las hay, y dispositivo.
    let diskLabel (disk: Disk) : string =
        let labels =
            match volumeLabels disk with
            | [] -> []
            | names -> [ names |> List.map (fun name -> $"«{name}»") |> String.concat " " ]

        String.concat " · " ([ diskName disk ] @ labels @ [ deviceName disk ])

    /// Una linea por elemento de lo que hay hoy en el disco.
    let contentLines (contents: Contents) : string list =
        match contents with
        | Blank -> [ "Sin particiones ni sistema de archivos" ]
        | Superfloppy info -> [ $"Sin tabla de particiones: {fsInfo info}" ]
        | Partitioned [] -> [ "Tabla de particiones vacía" ]
        | Partitioned partitions ->
            partitions
            |> List.map (fun partition ->
                let text =
                    match partition.FsInfo with
                    | Some info -> fsInfo info
                    | None -> "sin formato"

                $"{size partition.Length}: {text}")

    let ineligible (problem: Ineligible) : string =
        match problem with
        | SystemDisk -> "Es un disco del sistema."
        | ProtectedMount path -> $"Contiene una ruta protegida montada: {path}."
        | WriteProtected -> "Está protegido contra escritura."
        | NoMedia -> "No hay medio disponible."
        | ZeroSize -> "No se pudo leer el tamaño del disco."
        | NotPenDrive -> "No es un pen drive USB."

    let private forbiddenChar (c: char) : string =
        if Char.IsControl c
        then $"U+%04X{int c}"
        else string c

    let readError (error: MUsbFormat.Core.ReadError) : string =
        match error with
        | MUsbFormat.Core.Unavailable _ ->
            "No se pudo comunicar con el servicio de discos (UDisks2). Comprueba que está en ejecución."

    let readErrorDetailOption (error: MUsbFormat.Core.ReadError) : string option =
        match error with
        | MUsbFormat.Core.Unavailable message -> Some message

    /// Fraccion 0..1 como porcentaje con un decimal y coma. Los valores fuera de rango se recortan.
    let percent (fraction: float) : string =
        let clamped = max 0.0 (min 1.0 fraction)
        (clamped * 100.0).ToString ("0.0", numberFormat) + " %"

    let rate (bytesPerSecond: uint64) : string = size (Bytes.ofUInt64 bytesPerSecond) + "/s"

    /// Microsegundos desde epoch → DateTimeOffset, o None si excede el rango
    /// representable (253402300799999UL ms = 9999-12-31T23:59:59.999Z).
    let microsToInstantOption (micros: uint64) : DateTimeOffset option =
        let millis = micros / 1000UL

        if millis > 253402300799999UL then
            None
        else
            Some (DateTimeOffset.FromUnixTimeMilliseconds(int64 millis))

    /// Hora local de fin a partir de ExpectedEndTime (microsegundos desde epoch).
    /// El desfase se pasa de fuera para que sea puro y testeable.
    let endsAtOption (utcOffset: TimeSpan) (micros: uint64) : string option =
        match microsToInstantOption micros with
        | None -> None
        | Some instant ->
            let moment = instant.ToOffset utcOffset
            Some (moment.ToString ("dd/MM HH:mm", CultureInfo.InvariantCulture))

    let labelError (error: LabelError) : string =
        match error with
        | TooLong (max, actual, Utf16Units) -> $"La etiqueta tiene {actual} caracteres y el máximo es {max}."
        | TooLong (max, actual, Utf8Bytes) -> $"La etiqueta ocupa {actual} bytes y el máximo es {max} bytes."
        | ForbiddenChars chars ->
            let shown = chars |> List.map forbiddenChar |> String.concat " "
            $"La etiqueta contiene caracteres no permitidos: {shown}"

    let requestError (error: RequestError) : string =
        match error with
        | UnsupportedFs fs -> $"Este sistema no puede crear {fsName fs}."
        | InvalidLabel errors -> errors |> List.map labelError |> String.concat " "
        | MbrLimitExceeded diskSize -> $"MBR no admite discos de más de 2 TiB (este tiene {size diskSize})."
        | Fat32LimitExceeded diskSize -> $"FAT32 no se puede usar en discos de más de 2 TiB (este tiene {size diskSize})."

    let revalidateError (error: RevalidateError) : string =
        match error with
        | DiskGone -> "El pen drive ya no está conectado."
        | IdentityChanged -> "Se ha conectado otro dispositivo en su lugar."
        | ContentsChanged -> "El contenido del pen drive ha cambiado desde que se eligió. Revísalo y vuelve a intentarlo."
        | NoLongerEligible problems ->
            "Ya no se puede formatear: " + (problems |> List.map ineligible |> String.concat " ")

    let step (current: Step) : string =
        let eraseSuffix erase =
            match erase with
            | Quick -> ""
            | ZeroFill -> " y sobrescribir con ceros"

        match current with
        | Unmount _ -> "Desmontar volúmenes"
        | CreateTable (_, table, erase) -> $"Crear tabla de particiones {tableName table}{eraseSuffix erase}"
        | CreatePartitionAndFormat (_, _, fs, _) -> $"Crear partición y formatear como {fsName fs}"
        | FormatWhole (_, fs, _, erase) -> $"Formatear todo el disco como {fsName fs}{eraseSuffix erase}"

    let stepError (error: StepError) : string =
        match error with
        | NotAuthorized -> "No tienes autorización para formatear este dispositivo."
        | AuthDismissed -> "Se canceló la autenticación."
        | DeviceBusy -> "El dispositivo está ocupado. Cierra los programas que lo usen e inténtalo de nuevo."
        | DeviceGone -> "El dispositivo desapareció durante la operación."
        | InvalidObjectPath path -> $"Ruta de objeto no válida: {path}"
        | Failed _ -> "No se pudo completar la operación."
        | Cancelled -> "La operación se canceló."

    /// Mensaje tecnico crudo, para un detalle desplegable.
    let stepErrorDetailOption (error: StepError) : string option =
        match error with
        | Failed message -> Some message
        | InvalidObjectPath path -> Some path
        | _ -> None

    let formatError (error: FormatError) : string =
        match error with
        | NotEligible problems -> "No se puede formatear: " + (problems |> List.map ineligible |> String.concat " ")
        | InvalidRequest errors -> errors |> List.map requestError |> String.concat " "
        | Stale reason -> revalidateError reason
        | StepFailed (_, Cancelled) -> "Formateo cancelado."
        | StepFailed (failed, reason) -> $"Falló «{step failed}»: {stepError reason}"

    let formatErrorDetailOption (error: FormatError) : string option =
        match error with
        | StepFailed (_, reason) -> stepErrorDetailOption reason
        | _ -> None

    let penOption (disk: Disk) (problems: Ineligible list) : string =
        match problems with
        | [] -> diskLabel disk
        | _ -> diskLabel disk + " - " + (problems |> List.map ineligible |> String.concat " ")

    /// Problemas de la etiqueta tal como se escribe, para mostrarlos en vivo.
    let labelProblems (fs: FsKind) (text: string) : string list =
        match Label.create fs text with
        | Ok _ -> []
        | Error errors -> errors |> List.map labelError

    let isCancelled (error: FormatError) : bool =
        match error with
        | StepFailed (_, Cancelled) -> true
        | _ -> false

    /// Si el pen pudo cambiar: un paso de desmontaje que falla, o una revalidacion, no modifican nada.
    let failureNote (error: FormatError) : string =
        match error with
        | StepFailed (Unmount _, _)
        | NotEligible _
        | InvalidRequest _
        | Stale _ -> "No se ha modificado nada en el pen drive."
        | StepFailed (_, Cancelled) -> "El pen drive ha quedado sin formato o a medias. Puedes volver a formatearlo."
        | StepFailed _ ->
            "El pen drive puede haber quedado sin formato o a medias. Comprueba su estado antes de usarlo."


    let planSummary (plan: Plan) : string list =
        let request = Plan.request plan
        let labelText = FormatRequest.getLabel request |> Label.text

        [ $"Sistema de archivos: {fsName (FormatRequest.getFileSystem request)}"
          (match FormatRequest.getLayout request with
           | SingleFilesystem -> "Sin tabla de particiones"
           | PartitionTable table -> $"Tabla de particiones: {tableName table}")
          (if labelText = "" then "Sin etiqueta" else $"Etiqueta: {labelText}")
          $"Borrado: {eraseName (FormatRequest.getEraseMode request)}" ]

    module Captions =
        let appHeading = "Formatear pen drive"
        let penDrive = "Pen drive"
        let choosePen = "Elige un pen drive"
        let noPen = "Conecta un pen drive para empezar."
        let severalPens = "Hay varios pen drives conectados: elige uno de la lista."
        let currentContents = "Contenido actual (se borrará)"
        let filesystem = "Sistema de archivos"
        let partitioning = "Tabla de particiones"
        let erase = "Borrado"
        let volumeLabel = "Etiqueta del volumen"
        let labelHint = "Opcional"
        let formatButton = "Formatear…"
        let cancel = "Cancelar"
        let confirmTitle = "Confirmar formateo"
        let willErase = "Se borrará todo el contenido de:"
        let result = "Resultado"
        let stepsTitle = "Pasos"
        let startButton = "Borrar y formatear"
        let runningTitle = "Formateando…"
        let doNotClose =
            "No cierres la ventana ni desconectes el pen drive hasta que termine. La ventana no se puede cerrar mientras se escribe en el disco."
        let finishedTitle = "Formateo completado"
        let failedTitle = "No se pudo completar el formateo"
        let completedSteps = "Pasos completados"
        let technicalDetail = "Detalle técnico"
        let accept = "Aceptar"
        let retry = "Reintentar"
        let loading = "Buscando dispositivos…"
        let connectionLost = "Se perdió la comunicación con el servicio de discos. La información mostrada puede estar desactualizada."
        let eraseNote =
            "Sobrescribir con ceros es mucho más lento que el borrado rápido: puede llevar desde varios minutos hasta horas según el tamaño del pen drive."
        let cancelFormat = "Cancelar formateo"
        let cancelling = "Cancelando…"
        let cancellingNote = "Esperando a que el dispositivo termine la operación en curso."
        let cancelledTitle = "Formateo cancelado"
