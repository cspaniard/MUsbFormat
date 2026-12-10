module MUsbFormat.Domain.Tests.LabelTests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain

let text fs s = Label.create fs s |> Result.map Label.text

[<Fact>]
let ``FAT32 pasa la etiqueta a mayúsculas`` () =
    test <@ text Fat32 "usb_data" = Ok "USB_DATA" @>

[<Fact>]
let ``FAT32 acepta exactamente 11 y rechaza 12`` () =
    test <@ text Fat32 "ABCDEFGHIJK" = Ok "ABCDEFGHIJK" @>
    test <@ text Fat32 "ABCDEFGHIJKL" = Error [ TooLong(11, 12, Utf16Units) ] @>

[<Fact>]
let ``FAT32 rechaza punto y no-ASCII`` () =
    test <@ text Fat32 "A.B" = Error [ ForbiddenChars [ '.' ] ] @>
    test <@ text Fat32 "CAFÉ" = Error [ ForbiddenChars [ 'É' ] ] @>

[<Fact>]
let ``Los errores se acumulan`` () =
    test <@ text Fat32 "ABCDEFGHIJK.L" = Error [ TooLong(11, 13, Utf16Units); ForbiddenChars [ '.' ] ] @>

[<Fact>]
let ``exFAT respeta mayúsculas y minúsculas`` () =
    test <@ text ExFat "Fotos" = Ok "Fotos" @>

[<Fact>]
let ``ext4 mide en bytes UTF-8, no en caracteres`` () =
    // 8 x 'ñ' = 16 bytes: cabe. 9 x 'ñ' = 18 bytes: no.
    test <@ text Ext4 "ññññññññ" = Ok "ññññññññ" @>
    test <@ text Ext4 "ñññññññññ" = Error [ TooLong(16, 18, Utf8Bytes) ] @>

[<Fact>]
let ``Los caracteres de control se rechazan en todos los sistemas`` () =
    test <@ FsKind.all |> List.forall (fun fs -> text fs "a\tb" = Error [ ForbiddenChars [ '\t' ] ]) @>

[<Fact>]
let ``La etiqueta vacía es válida en todos los sistemas`` () =
    test <@ FsKind.all |> List.forall (fun fs -> Label.create fs "" |> Result.isOk) @>

[<Fact>]
let ``La etiqueta recuerda su sistema de ficheros`` () =
    test <@ Label.create Ext4 "x" |> Result.map Label.forFs = Ok Ext4 @>
