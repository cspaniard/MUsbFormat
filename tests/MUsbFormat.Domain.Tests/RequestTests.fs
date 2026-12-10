module MUsbFormat.Domain.Tests.RequestTests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.Domain.Tests.Fixtures

let create caps fs raw layout (d: Disk) =
    FormatRequest.create caps (formattable d) fs raw layout Quick

let errors caps fs raw layout d =
    match create caps fs raw layout d with
    | Ok _ -> []
    | Error es -> es

[<Fact>]
let ``Una petición válida se crea`` () =
    test <@ create caps Ext4 "datos" SingleFilesystem usbStick |> Result.isOk @>

[<Fact>]
let ``Rechaza un sistema de ficheros no soportado`` () =
    let noNtfs = { SupportedFs = set [ Fat32; ExFat; Ext4 ] }
    test <@ errors noNtfs Ntfs "X" SingleFilesystem usbStick = [ UnsupportedFs Ntfs ] @>

[<Fact>]
let ``La etiqueta inválida se envuelve en InvalidLabel`` () =
    test <@ errors caps Fat32 "ABCDEFGHIJKL" SingleFilesystem usbStick = [ InvalidLabel [ TooLong(11, 12, Utf16Units) ] ] @>

[<Fact>]
let ``MBR rechaza discos de más de 2 TiB pero GPT no`` () =
    let big = usbStick |> withSize (Bytes.tib 3UL)
    test <@ errors caps Ntfs "X" (PartitionTable Mbr) big = [ MbrLimitExceeded(Bytes.tib 3UL) ] @>
    test <@ errors caps Ntfs "X" (PartitionTable Gpt) big = [] @>

[<Fact>]
let ``MBR acepta exactamente 2 TiB`` () =
    let d = usbStick |> withSize (Bytes.tib 2UL)
    test <@ errors caps Ntfs "X" (PartitionTable Mbr) d = [] @>

[<Fact>]
let ``FAT32 rechaza más de 2 TiB sea cual sea la disposición`` () =
    let big = usbStick |> withSize (Bytes.tib 3UL)
    test <@ errors caps Fat32 "X" SingleFilesystem big = [ Fat32LimitExceeded(Bytes.tib 3UL) ] @>
    test <@ errors caps Fat32 "X" (PartitionTable Gpt) big = [ Fat32LimitExceeded(Bytes.tib 3UL) ] @>

[<Fact>]
let ``FAT32 permite más de 32 GiB`` () =
    let d = usbStick |> withSize (Bytes.gib 64UL)
    test <@ errors caps Fat32 "X" SingleFilesystem d = [] @>

[<Fact>]
let ``Los errores de la petición se acumulan`` () =
    let big = usbStick |> withSize (Bytes.tib 3UL)
    let noFat = { SupportedFs = set [ ExFat; Ntfs; Ext4 ] }

    test
        <@ errors noFat Fat32 "ABCDEFGHIJKL" (PartitionTable Mbr) big =
                [
                    UnsupportedFs Fat32
                    InvalidLabel [ TooLong(11, 12, Utf16Units) ]
                    MbrLimitExceeded(Bytes.tib 3UL)
                    Fat32LimitExceeded(Bytes.tib 3UL)
                ]
        @>
