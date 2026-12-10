module MUsbFormat.Domain.Tests.Fixtures

open MUsbFormat.Domain

let blockId s = BlockId.create s |> Option.get
let driveId s = DriveId.create s |> Option.get

let fsInfo (kind: FsKind) (label: string) (mounts: string list) : FsInfo =

    { Kind = Known kind
      FsLabel = label
      MountPoints = mounts }

/// Pen drive USB de 16 GiB, desmontado, sin tabla: el caso feliz.
let usbStick: Disk =
    { Block = blockId "sdb"
      Identity =
        { Drive = driveId "Kingston_DT"
          Vendor = "Kingston"
          Model = "DataTraveler"
          Serial = "0123456789"
          Size = Bytes.gib 16UL }
      Bus = Usb
      Removable = true
      HintSystem = false
      ReadOnly = false
      MediaAvailable = true
      MediaKind = ""
      RotationRate = -1
      Contents = Superfloppy(fsInfo Fat32 "PEN" []) }

let mountedAt (path: string) : Disk =
    { usbStick with Contents = Superfloppy(fsInfo Fat32 "PEN" [ path ]) }

let caps: Capabilities = { SupportedFs = set FsKind.all }

let formattable (d: Disk) : FormattableDisk =
    match Eligibility.check d with
    | Ok f -> f
    | Error es -> failwithf $"Fixture no elegible: %A{es}"

let label (fs: FsKind) (s: string) : Label =
    match Label.create fs s with
    | Ok l -> l
    | Error es -> failwithf $"Etiqueta de fixture inválida: %A{es}"

let request (layout: Layout) (fs: FsKind) (erase: EraseMode) (d: Disk) : FormatRequest =
    match FormatRequest.create caps (formattable d) fs "PEN" layout erase with
    | Ok r -> r
    | Error es -> failwithf $"Petición de fixture inválida: %A{es}"

let withSize (size: Bytes) (d: Disk) : Disk =
    { d with Disk.Identity.Size = size }

let partition (id: string) (mounts: string list) : Partition =
    { Id = blockId id
      Length = Bytes.gib 4UL
      FsInfo = Some(fsInfo Ext4 "data" mounts) }
