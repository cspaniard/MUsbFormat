module MUsbFormat.Domain.Tests.EligibilityTests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.Domain.Tests.Fixtures

let errors (d: Disk) : Ineligible list =
    match Eligibility.check d with
    | Ok _ -> []
    | Error es -> es

[<Fact>]
let ``Un pen USB desmontado es elegible y se conserva tal cual`` () =
    test <@ Eligibility.check usbStick |> Result.map FormattableDisk.disk = Ok usbStick @>

[<Theory>]
[<InlineData("/")>]
[<InlineData("/boot")>]
[<InlineData("/boot/efi")>]
[<InlineData("/home")>]
[<InlineData("/home/dsanroma/mnt")>]
[<InlineData("/boot/")>]
let ``Rechaza montajes en rutas protegidas`` (path: string) =
    test <@ errors (mountedAt path) = [ ProtectedMount path ] @>

[<Theory>]
[<InlineData("/run/media/dsanroma/PEN")>]
[<InlineData("/media/PEN")>]
[<InlineData("/homework")>]
[<InlineData("/bootleg")>]
let ``Acepta montajes fuera de rutas protegidas`` (path: string) =
    test <@ errors (mountedAt path) = [] @>

[<Fact>]
let ``Detecta montajes protegidos dentro de una partición`` () =
    let part =
        { Id = blockId "sdb1"
          Length = Bytes.gib 8UL
          FsInfo = Some(fsInfo Ext4 "root" [ "/" ]) }

    let d = { usbStick with Contents = Partitioned [ part ] }
    test <@ errors d = [ ProtectedMount "/" ] @>

[<Fact>]
let ``Una partición sin sistema de ficheros no aporta montajes`` () =
    let part =
        { Id = blockId "sdb1"
          Length = Bytes.gib 8UL
          FsInfo = None }

    test <@ errors { usbStick with Contents = Partitioned [ part ] } = [] @>

[<Fact>]
let ``Rechaza discos de sistema, de solo lectura y sin medio`` () =
    test <@ errors { usbStick with HintSystem = true } = [ SystemDisk ] @>
    test <@ errors { usbStick with ReadOnly = true } = [ WriteProtected ] @>
    test <@ errors { usbStick with MediaAvailable = false } = [ NoMedia ] @>

[<Fact>]
let ``Rechaza discos sin tamaño legible`` () =
    test <@ errors (withSize Bytes.zero usbStick) = [ ZeroSize ] @>

[<Fact>]
let ``Sin medio y sin tamaño se rechazan en el orden de las reglas`` () =
    test <@ errors (withSize Bytes.zero { usbStick with MediaAvailable = false }) = [ NoMedia; ZeroSize ] @>

[<Fact>]
let ``Un disco interno no extraíble no es externo, pero un USB no extraíble sí`` () =
    test <@ errors { usbStick with Bus = Usb; Removable = false } = [ Ineligible.NotPenDrive ] @>
