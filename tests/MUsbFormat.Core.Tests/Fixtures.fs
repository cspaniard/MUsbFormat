namespace MUsbFormat.Core.Tests

open System.Text
open MUsbFormat.Domain
open MUsbFormat.Core

module Fixtures =

    let blockIface = "org.freedesktop.UDisks2.Block"
    let fsIface = "org.freedesktop.UDisks2.Filesystem"
    let tableIface = "org.freedesktop.UDisks2.PartitionTable"
    let partIface = "org.freedesktop.UDisks2.Partition"
    let driveIface = "org.freedesktop.UDisks2.Drive"
    let managerIface = "org.freedesktop.UDisks2.Manager"
    let managerPath = "/org/freedesktop/UDisks2/Manager"
    let drivePath = "/org/freedesktop/UDisks2/drives/Kingston_DataTraveler_3_2e0_20CF30E118C4F190E61F7372"
    let sdaPath = "/org/freedesktop/UDisks2/block_devices/sda"
    let sda1Path = "/org/freedesktop/UDisks2/block_devices/sda1"

    let blk (path: string) : BlockId = BlockId.create path |> Option.get

    let props (kvs: (string * RawValue) list) : RawProps = Map.ofList kvs

    let mountsValue (paths: string list) : RawValue =
        paths |> List.map (fun p -> RBytes (Encoding.UTF8.GetBytes p)) |> RArray

    let mountChange (path: string) (paths: string list) : DbusChange =
        PropertiesChanged (path, fsIface, props [ "MountPoints", mountsValue paths ], [])

    let private blockProps (usage: string) (idType: string) (version: string) (label: string) (size: uint64) : RawProps =
        props [ "Drive", RObjectPath drivePath
                "Size", RUInt64 size
                "ReadOnly", RBool false
                "HintSystem", RBool false
                "IdUsage", RString usage
                "IdType", RString idType
                "IdVersion", RString version
                "IdLabel", RString label ]

    let private manager : RawInterfaces =
        Map.ofList [
            managerIface,
            props [ "SupportedFilesystems",
                    RArray (List.map RString [ "ext2"; "ext3"; "ext4"; "xfs"; "vfat"; "ntfs"; "f2fs"
                                               "nilfs2"; "exfat"; "btrfs"; "udf"; "swap" ]) ] ]

    let private kingston : RawInterfaces =
        Map.ofList [
            driveIface,
            props [ "Vendor", RString "Kingston"
                    "Model", RString "DataTraveler 3.0"
                    "Serial", RString "20CF30E118C4F190E61F7372"
                    "ConnectionBus", RString "usb"
                    "Removable", RBool true
                    "MediaAvailable", RBool true
                    "Optical", RBool false ] ]

    /// Kingston con tabla dos y una particion NTFS montada en /run/media.
    let mountedStick : RawObjects =
        let disk : RawInterfaces =
            Map.ofList [ blockIface, blockProps "" "" "" "" 30943995904UL
                         tableIface, props [ "Partitions", RArray [ RObjectPath sda1Path ]; "Type", RString "dos" ] ]

        let partition : RawInterfaces =
            Map.ofList [ blockIface, blockProps "filesystem" "ntfs" "" "PTW_1" 30942947328UL
                         fsIface, props [ "MountPoints", mountsValue [ "/run/media/dsanroma/PTW_1" ] ]
                         partIface,
                         props [ "Number", RUInt32 1u
                                 "Type", RString "0x07"
                                 "Offset", RUInt64 1048576UL
                                 "Size", RUInt64 30942947328UL
                                 "Table", RObjectPath sdaPath ] ]

        Map.ofList [ managerPath, manager; drivePath, kingston; sdaPath, disk; sda1Path, partition ]
