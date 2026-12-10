namespace MUsbFormat.Domain

type Identity = {
    Drive: DriveId
    Vendor: string
    Model: string
    Serial: string
    Size: Bytes
}

type Bus =
    | Usb
    | Mmc
    | Ata
    | Nvme
    | OtherBus of string

/// Sistema de ficheros detectado: uno que sabemos crear, o uno que solo reconocemos por nombre.
type FsType =
    | Known of FsKind
    | Unrecognized of string

type FsInfo = {
    Kind: FsType
    FsLabel: string
    MountPoints: string list
}

type Partition = {
    Id: BlockId
    Length: Bytes
    FsInfo: FsInfo option
}

/// Blank: sin tabla ni sistema de ficheros.
/// Superfloppy: sistema de ficheros directamente en el disco, sin tabla.
/// Partitioned: con tabla (puede estar vacía).
type Contents =
    | Blank
    | Superfloppy of FsInfo
    | Partitioned of Partition list

/// Foto de lo observado. Es público a propósito: la realidad puede ser rara,
/// y Eligibility es quien decide qué se acepta.
type Disk = {
    Block: BlockId
    Identity: Identity
    Bus: Bus
    Removable: bool
    HintSystem: bool
    ReadOnly: bool
    MediaAvailable: bool
    MediaKind: string
    RotationRate: int
    Contents: Contents
}

module Disk =

    let fsInfos (disk: Disk) : FsInfo list =
        match disk.Contents with
        | Blank -> []
        | Superfloppy fsInfo -> [ fsInfo ]
        | Partitioned partitionList -> partitionList |> List.choose _.FsInfo

    let mountPoints (disk: Disk) : string list =
        fsInfos disk |> List.collect _.MountPoints
