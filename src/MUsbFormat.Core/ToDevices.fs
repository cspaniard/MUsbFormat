namespace MUsbFormat.Core

open MUsbFormat.Domain

type SkipReason =
    | NotADrive
    | OpticalDrive
    | DriveNotInRaw of drivePath: string
    | InvalidPath

type SkippedObject = {
    SkippedPath: string
    SkipWhy: SkipReason
}

type DeviceSnapshot = {
    Disks: Disk list
    Caps: Capabilities
    Omitted: SkippedObject list
}

module ToDevices =

    let [<Literal>] private blockInterface = "org.freedesktop.UDisks2.Block"
    let [<Literal>] private filesystemInterface = "org.freedesktop.UDisks2.Filesystem"
    let [<Literal>] private tableInterface = "org.freedesktop.UDisks2.PartitionTable"
    let [<Literal>] private partitionInterface = "org.freedesktop.UDisks2.Partition"
    let [<Literal>] private driveInterface = "org.freedesktop.UDisks2.Drive"
    let [<Literal>] private nvmeControllerInterface = "org.freedesktop.UDisks2.NVMe.Controller"
    let [<Literal>] private managerInterface = "org.freedesktop.UDisks2.Manager"
    let [<Literal>] private managerPath = "/org/freedesktop/UDisks2/Manager"

    /// Decodificacion tolerante: nunca lanza, lo que no encaja es None o lista vacia.
    module private Decode =

        let getProperty (interfaceName: string) (propertyName: string) (rawInterfaces: RawInterfaces) : RawValue option =

            rawInterfaces
            |> Map.tryFind interfaceName
            |> Option.bind (Map.tryFind propertyName)

        let asString (rawValueOption: RawValue option) : string option =

            match rawValueOption with
            | Some (RString s) -> Some s
            | _ -> None

        let asBool (rawValueOption: RawValue option) : bool option =

            match rawValueOption with
            | Some (RBool b) -> Some b
            | _ -> None

        let asInt32 (rawValueOption: RawValue option) : int option =

            match rawValueOption with
            | Some (RInt32 n) -> Some n
            | _ -> None

        let asUInt64 (rawValueOption: RawValue option) : uint64 option =

            match rawValueOption with
            | Some (RUInt64 n) -> Some n
            | Some (RUInt32 n) -> Some (uint64 n)
            | Some (RUInt16 n) -> Some (uint64 n)
            | Some (RByte n) -> Some (uint64 n)
            | Some (RInt64 n) when n >= 0L -> Some (uint64 n)
            | Some (RInt32 n) when n >= 0 -> Some (uint64 n)
            | _ -> None

        let asObjectPath (rawValueOption: RawValue option) : string option =

            match rawValueOption with
            | Some (RObjectPath p) -> Some p
            | _ -> None

        let asStrings (rawValueOption: RawValue option) : string list =

            match rawValueOption with
            | Some (RArray items) ->
                items |> List.choose (function RString s -> Some s | _ -> None)
            | _ -> []

        /// aay: un elemento por punto de montaje, con recorte defensivo del nulo final.
        let asMountPoints (rawValueOption: RawValue option) : string list =

            match rawValueOption with
            | Some (RArray rawValues) ->
                rawValues
                |> List.choose (function
                    | RBytes bytes -> Some ((System.Text.Encoding.UTF8.GetString bytes).TrimEnd('\u0000'))
                    | _ -> None)
                |> List.filter (fun s -> s <> "")
            | _ -> []

    let private fsTypeOf (idType: string) (idUsage: string) (idVersion: string) : FsType =

        match idType, idVersion with
        | "vfat", "FAT32" -> Known Fat32
        | "vfat", "" -> Unrecognized "vfat"
        | "vfat", version -> Unrecognized ("vfat " + version)
        | "exfat", _ -> Known ExFat
        | "ntfs", _ -> Known Ntfs
        | "ext4", _ -> Known Ext4
        | "", _ -> Unrecognized idUsage
        | other, _ -> Unrecognized other

    /// Hay FsInfo si algo identifica contenido: interfaz Filesystem, IdUsage o IdType.
    let private fsInfoOf (rawInterfaces: RawInterfaces) : FsInfo option =

        let blockDeviceText name =
            rawInterfaces
            |> Decode.getProperty blockInterface name
            |> Decode.asString
            |> Option.defaultValue ""

        let idUsage = blockDeviceText "IdUsage"
        let idType = blockDeviceText "IdType"

        if Map.containsKey filesystemInterface rawInterfaces || idUsage <> "" || idType <> "" then
            Some ({
                Kind = fsTypeOf idType idUsage (blockDeviceText "IdVersion")
                FsLabel = blockDeviceText "IdLabel"
                MountPoints = rawInterfaces
                            |> Decode.getProperty filesystemInterface "MountPoints"
                            |> Decode.asMountPoints
            } : FsInfo)
        else
            None

    let private capabilitiesOf (objects: RawObjects) : Capabilities =
        let kinds =
            objects
            |> Map.tryFind managerPath
            |> Option.defaultValue Map.empty
            |> Decode.getProperty managerInterface "SupportedFilesystems"
            |> Decode.asStrings
            |> List.choose (
                    function
                    | "vfat" -> Some Fat32
                    | "exfat" -> Some ExFat
                    | "ntfs" -> Some Ntfs
                    | "ext4" -> Some Ext4
                    | _ -> None
               )

        { SupportedFs = Set.ofList kinds } : Capabilities

    let private busOf (driveInterfaces: RawInterfaces) : Bus =

        if Map.containsKey nvmeControllerInterface driveInterfaces then
            Nvme
        else
            let connectionBus =
                driveInterfaces
                |> Decode.getProperty driveInterface "ConnectionBus"
                |> Decode.asString
                |> Option.defaultValue ""

            match connectionBus with
            | "usb" -> Usb
            | "sdio" -> Mmc                             // sin confirmar con un lector real
            | "ata" -> Ata                              // sin confirmar como valor de ConnectionBus
            | other -> OtherBus other

    /// Particiones cuyo Partition.Table apunta al disco, en orden de Offset (no de path:
    /// sda10 va antes que sda2 en un Map).
    let private partitionsOf (diskPath: string) (rawObjects: RawObjects) : Partition list =

        rawObjects
        |> Map.toList
        |> List.choose (fun (path, rawInterfaces) ->
            match Map.tryFind partitionInterface rawInterfaces with
            | Some partProps when Decode.asObjectPath (Map.tryFind "Table" partProps) = Some diskPath ->
                BlockId.create path
                |> Option.map (fun blockId ->
                    let number name = Decode.asUInt64 (Map.tryFind name partProps) |> Option.defaultValue 0UL
                    number "Offset",
                    ({ Id = blockId
                       Length = Bytes.ofUInt64 (number "Size")
                       FsInfo = fsInfoOf rawInterfaces } : Partition))
            | _ -> None)
        |> List.sortBy (fun (offset, partition) -> offset, BlockId.value partition.Id)
        |> List.map snd

    let private diskOf (rawObjects: RawObjects) (path: string)
                       (rawInterfaces: RawInterfaces) : Result<Disk, SkipReason> =

        let getBlockPropValue name = rawInterfaces |> Decode.getProperty blockInterface name

        match getBlockPropValue "Drive" |> Decode.asObjectPath with
        | None
        | Some "/" -> Error NotADrive
        | Some drivePath ->
            match Map.tryFind drivePath rawObjects with
            | Some driveInterfaces when Map.containsKey driveInterface driveInterfaces ->
                let getDrivePropValue propName = driveInterfaces |> Decode.getProperty driveInterface propName
                let getDrivePropText name = getDrivePropValue name |> Decode.asString |> Option.defaultValue ""
                let getDrivePropFlag name fallback = getDrivePropValue name |> Decode.asBool |> Option.defaultValue fallback
                let getBlockPropFlag name fallback = getBlockPropValue name |> Decode.asBool |> Option.defaultValue fallback

                if getDrivePropFlag "Optical" false then
                    Error OpticalDrive
                else
                    match DriveId.create drivePath, BlockId.create path with
                    | Some driveId, Some blockId ->
                        let contents =
                            if Map.containsKey tableInterface rawInterfaces then
                                Partitioned (partitionsOf path rawObjects)
                            else
                                match fsInfoOf rawInterfaces with
                                | Some fs -> Superfloppy fs
                                | None -> Blank

                        Ok ({
                            Block = blockId
                            Identity = {
                                Drive = driveId
                                Vendor = getDrivePropText "Vendor"
                                Model = getDrivePropText "Model"
                                Serial = getDrivePropText "Serial"
                                Size = getBlockPropValue "Size"
                                       |> Decode.asUInt64
                                       |> Option.defaultValue 0UL
                                       |> Bytes.ofUInt64
                            }
                            Bus = busOf driveInterfaces
                            Removable = getDrivePropFlag "Removable" false
                            HintSystem = getBlockPropFlag "HintSystem" true
                            ReadOnly = getBlockPropFlag "ReadOnly" true
                            MediaAvailable = getDrivePropFlag "MediaAvailable" false
                            MediaKind = getDrivePropText "Media"
                            RotationRate = getDrivePropValue "RotationRate" |> Decode.asInt32 |> Option.defaultValue -1
                            Contents = contents } : Disk)
                    | _ -> Error InvalidPath
            | _ -> Error (DriveNotInRaw drivePath)

    let toDevices (objects: RawObjects) : DeviceSnapshot =

        let results =
            objects
            |> Map.toList
            |> List.choose (fun (path, ifaces) ->
                if Map.containsKey blockInterface ifaces && not (Map.containsKey partitionInterface ifaces) then
                    Some (path, diskOf objects path ifaces)
                else
                    None)

        { Disks = results |> List.choose (function _, Ok disk -> Some disk | _ -> None)
          Caps = capabilitiesOf objects
          Omitted =
            results
            |> List.choose (function
                | path, Error why -> Some { SkippedPath = path; SkipWhy = why }
                | _ -> None) } : DeviceSnapshot
