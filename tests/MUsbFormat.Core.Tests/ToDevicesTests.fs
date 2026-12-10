namespace MUsbFormat.Core.Tests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.Core

module ToDevicesTests =

    let private blockIface = "org.freedesktop.UDisks2.Block"
    let private fsIface = "org.freedesktop.UDisks2.Filesystem"
    let private tableIface = "org.freedesktop.UDisks2.PartitionTable"
    let private partIface = "org.freedesktop.UDisks2.Partition"
    let private driveIface = "org.freedesktop.UDisks2.Drive"
    let private managerPath = "/org/freedesktop/UDisks2/Manager"
    let private drivePath = "/org/freedesktop/UDisks2/drives/Kingston_DataTraveler_3_2e0_20CF30E118C4F190E61F7372"
    let private sda = "/org/freedesktop/UDisks2/block_devices/sda"
    let private sda1 = "/org/freedesktop/UDisks2/block_devices/sda1"
    let private sda2 = "/org/freedesktop/UDisks2/block_devices/sda2"
    let private sda10 = "/org/freedesktop/UDisks2/block_devices/sda10"

    let private props (kvs: (string * RawValue) list) : RawProps = Map.ofList kvs

    let private bytesOf (s: string) = RBytes (System.Text.Encoding.UTF8.GetBytes s)

    let private manager : RawInterfaces =
        Map.ofList [
            "org.freedesktop.UDisks2.Manager",
            props [ "SupportedFilesystems",
                    RArray (List.map RString [ "ext2"; "ext4"; "xfs"; "vfat"; "ntfs"; "exfat"; "btrfs"; "swap" ]) ] ]

    let private kingston : RawInterfaces =
        Map.ofList [
            driveIface,
            props [ "Vendor", RString "Kingston"
                    "Model", RString "DataTraveler 3.0"
                    "Serial", RString "20CF30E118C4F190E61F7372"
                    "ConnectionBus", RString "usb"
                    "Removable", RBool true
                    "MediaRemovable", RBool false
                    "MediaAvailable", RBool true
                    "Optical", RBool false ] ]

    let private block (usage: string) (idType: string) (version: string) (label: string) : RawProps =
        props [ "Drive", RObjectPath drivePath
                "Size", RUInt64 30943995904UL
                "ReadOnly", RBool false
                "HintSystem", RBool false
                "IdUsage", RString usage
                "IdType", RString idType
                "IdVersion", RString version
                "IdLabel", RString label ]

    let private filesystemOf (mounts: RawValue list) : RawProps = props [ "MountPoints", RArray mounts ]

    let private blankDisk : RawInterfaces = Map.ofList [ blockIface, block "" "" "" "" ]

    let private vfatDisk : RawInterfaces =
        Map.ofList [ blockIface, block "filesystem" "vfat" "FAT32" "TESTVFAT"
                     fsIface, filesystemOf [] ]

    let private tableDisk : RawInterfaces =
        Map.ofList [ blockIface, block "" "" "" ""
                     tableIface, props [ "Partitions", RArray []; "Type", RString "dos" ] ]

    let private withDisk (diskIfaces: RawInterfaces) : RawObjects =
        Map.ofList [ managerPath, manager; drivePath, kingston; sda, diskIfaces ]

    let private snapshotOf (diskIfaces: RawInterfaces) : DeviceSnapshot =
        ToDevices.toDevices (withDisk diskIfaces)

    let private onlyDisk (diskIfaces: RawInterfaces) : Disk =
        (snapshotOf diskIfaces).Disks |> List.exactlyOne

    let private partitionObject (path: string) (offset: uint64) : string * RawInterfaces =
        path,
        Map.ofList [ blockIface, block "filesystem" "ntfs" "" "PTW_1"
                     fsIface, filesystemOf []
                     partIface,
                     props [ "Table", RObjectPath sda
                             "Offset", RUInt64 offset
                             "Size", RUInt64 1048576UL
                             "Number", RUInt32 1u ] ]

    [<Fact>]
    let ``superfloppy vfat real`` () =
        let disk = onlyDisk vfatDisk
        test <@ disk.Contents = Superfloppy { Kind = Known Fat32; FsLabel = "TESTVFAT"; MountPoints = [] } @>

    [<Fact>]
    let ``superfloppy exfat real`` () =
        let disk =
            onlyDisk (Map.ofList [ blockIface, block "filesystem" "exfat" "1.0" "TESTEXFAT"
                                   fsIface, filesystemOf [] ])
        test <@ disk.Contents = Superfloppy { Kind = Known ExFat; FsLabel = "TESTEXFAT"; MountPoints = [] } @>

    [<Fact>]
    let ``blank real: solo Block con Id vacios`` () =
        test <@ (onlyDisk blankDisk).Contents = Blank @>

    [<Fact>]
    let ``tabla dos vacia es Partitioned vacio`` () =
        test <@ (onlyDisk tableDisk).Contents = Partitioned [] @>

    [<Fact>]
    let ``estado intermedio real: IdUsage filesystem sin interfaz Filesystem es Superfloppy sin montajes`` () =
        let disk = onlyDisk (Map.ofList [ blockIface, block "filesystem" "vfat" "FAT32" "TESTVFAT" ])
        test <@ disk.Contents = Superfloppy { Kind = Known Fat32; FsLabel = "TESTVFAT"; MountPoints = [] } @>

    [<Fact>]
    let ``MountPoints con y sin nulo final`` () =
        let mounts = "/run/media/dsanroma/TESTVFAT"
        let withNul = RBytes (Array.append (System.Text.Encoding.UTF8.GetBytes mounts) [| 0uy |])
        let build (mountValue: RawValue) =
            onlyDisk (Map.ofList [ blockIface, block "filesystem" "vfat" "FAT32" "TESTVFAT"
                                   fsIface, filesystemOf [ mountValue ] ])
        test <@ Disk.mountPoints (build (bytesOf mounts)) = [ mounts ] @>
        test <@ Disk.mountPoints (build withNul) = [ mounts ] @>

    [<Fact>]
    let ``vfat con version distinta de FAT32 no se declara Fat32 (entrada hipotetica)`` () =
        let disk =
            onlyDisk (Map.ofList [ blockIface, block "filesystem" "vfat" "FAT16" "X"
                                   fsIface, filesystemOf [] ])
        test <@ disk.Contents = Superfloppy { Kind = Unrecognized "vfat FAT16"; FsLabel = "X"; MountPoints = [] } @>

    [<Fact>]
    let ``otro IdUsage sin tabla no es Blank (entrada hipotetica)`` () =
        let disk = onlyDisk (Map.ofList [ blockIface, block "crypto" "xyz" "" "" ])
        test <@ disk.Contents = Superfloppy { Kind = Unrecognized "xyz"; FsLabel = ""; MountPoints = [] } @>

    [<Fact>]
    let ``Removable sale de Drive.Removable y el Kingston es elegible`` () =
        let disk = onlyDisk vfatDisk
        test <@ disk.Removable @>
        test <@ disk.Bus = Usb @>
        test <@ Result.isOk (Eligibility.check disk) @>

    [<Fact>]
    let ``Identity sale del Drive y de Block.Size`` () =
        let disk = onlyDisk vfatDisk
        test <@ disk.Identity.Vendor = "Kingston" @>
        test <@ disk.Identity.Serial = "20CF30E118C4F190E61F7372" @>
        test <@ disk.Identity.Size = Bytes.ofUInt64 30943995904UL @>
        test <@ Some disk.Identity.Drive = DriveId.create drivePath @>

    [<Fact>]
    let ``particiones ordenadas por Offset, no por path`` () =
        let objects =
            Map.ofList [ managerPath, manager
                         drivePath, kingston
                         sda, tableDisk
                         partitionObject sda1 1048576UL
                         partitionObject sda2 2097152UL
                         partitionObject sda10 3145728UL ]
        let disk = (ToDevices.toDevices objects).Disks |> List.exactlyOne
        let ids =
            match disk.Contents with
            | Partitioned ps -> ps |> List.map (fun p -> BlockId.value p.Id)
            | _ -> []
        test <@ ids = [ sda1; sda2; sda10 ] @>

    [<Fact>]
    let ``particion NTFS real: tipo, etiqueta y longitud`` () =
        let objects =
            Map.ofList [ managerPath, manager; drivePath, kingston; sda, tableDisk; partitionObject sda1 1048576UL ]
        let disk = (ToDevices.toDevices objects).Disks |> List.exactlyOne
        let fs = match disk.Contents with Partitioned [ p ] -> p.FsInfo | _ -> None
        test <@ fs = Some { Kind = Known Ntfs; FsLabel = "PTW_1"; MountPoints = [] } @>

    [<Fact>]
    let ``NVMe se detecta por la interfaz Controller aunque ConnectionBus este vacio`` () =
        let nvmeDrive : RawInterfaces =
            Map.ofList [ driveIface, props [ "ConnectionBus", RString ""; "Removable", RBool false; "MediaAvailable", RBool true ]
                         "org.freedesktop.UDisks2.NVMe.Controller", props [ "SmartTemperature", RUInt16 304us ] ]
        let objects =
            Map.ofList [ managerPath, manager
                         drivePath, nvmeDrive
                         sda, Map.ofList [ blockIface, props [ "Drive", RObjectPath drivePath; "HintSystem", RBool true ] ] ]
        let disk = (ToDevices.toDevices objects).Disks |> List.exactlyOne
        test <@ disk.Bus = Nvme @>
        test <@ disk.HintSystem @>

    [<Fact>]
    let ``sin propiedades los defaults rechazan`` () =
        let objects =
            Map.ofList [ drivePath, Map.ofList [ driveIface, props [] ]
                         sda, Map.ofList [ blockIface, props [ "Drive", RObjectPath drivePath ] ] ]
        let disk = (ToDevices.toDevices objects).Disks |> List.exactlyOne
        test <@ disk.HintSystem && disk.ReadOnly && not disk.MediaAvailable && not disk.Removable @>

    [<Fact>]
    let ``Block sin Drive real se omite con motivo`` () =
        let objects =
            Map.ofList [ sda, Map.ofList [ blockIface, props [ "Drive", RObjectPath "/" ] ] ]
        let snapshot = ToDevices.toDevices objects
        test <@ snapshot.Disks = [] @>
        test <@ snapshot.Omitted = [ { SkippedPath = sda; SkipWhy = NotADrive } ] @>

    [<Fact>]
    let ``Block cuyo Drive no esta en Raw se omite con motivo`` () =
        let objects = Map.ofList [ sda, Map.ofList [ blockIface, block "" "" "" "" ] ]
        let snapshot = ToDevices.toDevices objects
        test <@ snapshot.Omitted = [ { SkippedPath = sda; SkipWhy = DriveNotInRaw drivePath } ] @>

    [<Fact>]
    let ``unidad optica se omite`` () =
        let optical : RawInterfaces =
            Map.ofList [ driveIface, props [ "Optical", RBool true; "Removable", RBool true; "MediaAvailable", RBool true ] ]
        let objects =
            Map.ofList [ drivePath, optical; sda, Map.ofList [ blockIface, block "" "" "" "" ] ]
        test <@ (ToDevices.toDevices objects).Omitted = [ { SkippedPath = sda; SkipWhy = OpticalDrive } ] @>

    [<Fact>]
    let ``Capabilities toma solo los FS que sabemos crear`` () =
        let caps = (snapshotOf vfatDisk).Caps
        test <@ caps.SupportedFs = set [ Fat32; ExFat; Ntfs; Ext4 ] @>

    [<Fact>]
    let ``sin Manager no hay capacidades`` () =
        let objects = Map.ofList [ drivePath, kingston; sda, vfatDisk ]
        test <@ (ToDevices.toDevices objects).Caps.SupportedFs = Set.empty @>

    // Secuencia real de PartitionTable.CreatePartitionAndFormat sobre sda con tabla dos vacia.
    [<Fact>]
    let ``secuencia real de CreatePartitionAndFormat: toDevices en cada estado intermedio`` () =
        let start = withDisk tableDisk

        let partitionProps =
            props [ "Number", RUInt32 1u
                    "Type", RString "0x83"
                    "Offset", RUInt64 1048576UL
                    "Size", RUInt64 30942947328UL
                    "Table", RObjectPath sda ]

        let vfatIds =
            props [ "IdUsage", RString "filesystem"; "IdType", RString "vfat"
                    "IdVersion", RString "FAT32"; "IdLabel", RString "RACETEST" ]

        let steps =
            [ InterfacesAdded (sda1, Map.ofList [ blockIface, block "" "" "" ""; partIface, partitionProps ])
              PropertiesChanged (sda, tableIface, props [ "Partitions", RArray [ RObjectPath sda1 ] ], [])
              PropertiesChanged (sda1, partIface, props [ "Type", RString "0x07" ], [])
              PropertiesChanged (sda1, blockIface, vfatIds, [])
              InterfacesAdded (sda1, Map.ofList [ fsIface, props [ "MountPoints", RArray []; "Size", RUInt64 0UL ] ])
              PropertiesChanged (sda1, fsIface, Map.empty, [ "Size" ]) ]

        let partitionsAfter (k: int) : (Bytes * FsInfo option) list =
            let disk = (ToDevices.toDevices (Raw.applyAll (List.take k steps) start)).Disks |> List.exactlyOne
            match disk.Contents with
            | Partitioned ps -> ps |> List.map (fun p -> p.Length, p.FsInfo)
            | _ -> []

        let partitionSize = Bytes.ofUInt64 30942947328UL
        let fat32 = Some { Kind = Known Fat32; FsLabel = "RACETEST"; MountPoints = [] }

        test <@ partitionsAfter 0 = [] @>
        // Partition y Block ya existen, pero Partitions de la tabla todavia no la lista.
        test <@ partitionsAfter 1 = [ partitionSize, None ] @>
        test <@ partitionsAfter 3 = [ partitionSize, None ] @>
        // Block dice vfat y la interfaz Filesystem aun no existe.
        test <@ partitionsAfter 4 = [ partitionSize, fat32 ] @>
        test <@ partitionsAfter 6 = [ partitionSize, fat32 ] @>
