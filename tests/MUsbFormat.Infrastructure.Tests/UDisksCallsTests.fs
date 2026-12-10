module MUsbFormat.Infrastructure.Tests.UDisksCallsTests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.Infrastructure

let private labelOf (fs: FsKind) (text: string) : Label =
    match Label.create fs text with
    | Ok label -> label
    | Error problems -> failwithf $"Etiqueta invalida: %A{problems}"

[<Fact>]
let ``tipos de sistema de ficheros y de tabla`` () =
    test <@ UDisksCalls.fsType Fat32 = "vfat" @>
    test <@ UDisksCalls.fsType ExFat = "exfat" @>
    test <@ UDisksCalls.fsType Ntfs = "ntfs" @>
    test <@ UDisksCalls.fsType Ext4 = "ext4" @>
    test <@ UDisksCalls.tableType Mbr = "dos" @>
    test <@ UDisksCalls.tableType Gpt = "gpt" @>

[<Fact>]
let ``tipos de particion`` () =
    test <@ UDisksCalls.partitionType Mbr Fat32 = "0x0c" @>
    test <@ UDisksCalls.partitionType Mbr ExFat = "0x07" @>
    test <@ UDisksCalls.partitionType Mbr Ntfs = "0x07" @>
    test <@ UDisksCalls.partitionType Mbr Ext4 = "0x83" @>
    test <@ UDisksCalls.partitionType Gpt Ext4 = "0fc63daf-8483-4772-8e79-3d69d8477de4" @>
    test <@ UDisksCalls.partitionType Gpt Fat32 = UDisksCalls.partitionType Gpt Ntfs @>

[<Fact>]
let ``ZeroFill se traduce a erase zero y Quick a nada`` () =
    let zero = UDisksCalls.eraseOptions ZeroFill
    test <@ zero |> List.map fst = [ "erase" ] @>
    let value = (snd (List.head zero)).GetString()
    test <@ value = "zero" @>
    test <@ UDisksCalls.eraseOptions Quick = [] @>

[<Fact>]
let ``etiqueta y take-ownership solo donde toca`` () =
    let ext4 = UDisksCalls.formatOptions Ext4 (labelOf Ext4 "datos")
    test <@ ext4 |> List.map fst = [ "label"; "take-ownership" ] @>
    let label = (snd (List.head ext4)).GetString()
    test <@ label = "datos" @>

    let exfat = UDisksCalls.formatOptions ExFat (labelOf ExFat "datos")
    test <@ exfat |> List.map fst = [ "label" ] @>

[<Fact>]
let ``una etiqueta vacia no se envia`` () =
    test <@ UDisksCalls.formatOptions ExFat (labelOf ExFat "") = [] @>
    test <@ UDisksCalls.formatOptions Ext4 (labelOf Ext4 "") |> List.map fst = [ "take-ownership" ] @>

[<Fact>]
let ``rutas de objeto validas`` () =
    test <@ UDisksCalls.isValidObjectPath "/org/freedesktop/UDisks2/block_devices/sda1" @>
    test <@ UDisksCalls.isValidObjectPath "/org/freedesktop/UDisks2/drives/Kingston_DataTraveler_3_2e0_20CF30E118C4F190E61F7372" @>
    test <@ UDisksCalls.isValidObjectPath "/" @>

[<Fact>]
let ``rutas de objeto invalidas`` () =
    for path in [ ""; "sda"; "/a//b"; "/a/"; "/a-b"; "sda1/" ] do
        test <@ not (UDisksCalls.isValidObjectPath path) @>

[<Fact>]
    let ``una ruta de job real es un object path valido`` () =
        test <@ UDisksCalls.isValidObjectPath "/org/freedesktop/UDisks2/jobs/65" @>
