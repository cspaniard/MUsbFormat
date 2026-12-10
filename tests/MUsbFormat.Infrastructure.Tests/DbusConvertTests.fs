module MUsbFormat.Infrastructure.Tests.DbusConvertTests

open Xunit
open Swensen.Unquote
open Tmds.DBus.Protocol
open MUsbFormat.Core
open MUsbFormat.Infrastructure

let private convert (v: VariantValue) : RawValue = DbusConvert.ofVariant v

// Valores sacados de los volcados reales (Drive Kingston, NVMe, sda1).

[<Fact>]
let ``escalares reales`` () =
    test <@ convert (VariantValue.String "usb") = RString "usb" @>
    test <@ convert (VariantValue.UInt64 30943995904UL) = RUInt64 30943995904UL @>
    test <@ convert (VariantValue.Int32(-1)) = RInt32(-1) @>
    test <@ convert (VariantValue.Bool true) = RBool true @>
    test <@ convert (VariantValue.UInt32 1u) = RUInt32 1u @>
    test <@ convert (VariantValue.UInt16 305us) = RUInt16 305us @>

[<Fact>]
let ``Block.Drive es una ruta de objeto`` () =
    let path = "/org/freedesktop/UDisks2/drives/Kingston_DataTraveler_3_2e0_20CF30E118C4F190E61F7372"
    test <@ convert (VariantValue.ObjectPath(ObjectPath(path))) = RObjectPath path @>

[<Fact>]
let ``bytestring con nulo final se conserva tal cual`` () =
    let bytes = [| 47uy; 100uy; 0uy |]
    test <@ convert (VariantValue.Array bytes) = RBytes bytes @>

[<Fact>]
let ``as y ao`` () =
    test <@ convert (VariantValue.Array [| "ext2"; "ext4" |]) = RArray [ RString "ext2"; RString "ext4" ] @>
    test <@ convert (VariantValue.Array [| ObjectPath "/a"; ObjectPath "/b" |]) = RArray [ RObjectPath "/a"; RObjectPath "/b" ] @>

[<Fact>]
let ``un variant anidado se desenvuelve`` () =
    test <@ convert (VariantValue.Variant(VariantValue.String "x")) = RString "x" @>

[<Fact>]
let ``array de variants`` () =
    let value = VariantValue.ArrayOfVariant [| VariantValue.String "a"; VariantValue.UInt32 7u |]
    test <@ convert value = RArray [ RString "a"; RUInt32 7u ] @>

[<Fact>]
let ``int16 cae en ROther y el double finito es RDouble`` () =
    test <@ convert (VariantValue.Int16 5s) = ROther "n" @>
    test <@ convert (VariantValue.Double 1.5) = RDouble 1.5 @>
    test <@ convert (VariantValue.Double nan) = ROther "d" @>
    test <@ convert (VariantValue.Double infinity) = ROther "d" @>

[<Fact>]
let ``struct cae en ROther con la firma reconstruida`` () =
    test <@ convert (VariantValue.Struct(VariantValue.String "x", VariantValue.Int32 1)) = ROther "(si)" @>

[<Fact>]
let ``signatureOf de arrays con elementos`` () =
    test <@ DbusConvert.signatureOf (VariantValue.Array [| 1uy |]) = "ay" @>
    test <@ DbusConvert.signatureOf (VariantValue.Array [| "x" |]) = "as" @>

// SIN CONFIRMAR: la construccion de estos valores en los tests (Dict y Array anidado). Si fallan en
// compilacion o con una excepcion en tiempo de ejecucion, el problema esta en el fixture, no en ofVariant.

[<Fact>]
let ``Drive Configuration real: a{sv} vacio`` () =
    let empty = Dict<string, VariantValue>()
    test <@ convert (empty.AsVariantValue()) = ROther "a{sv}" @>

[<Fact>]
let ``entrada fstab real: struct con a{sv}`` () =
    let options = Dict<string, VariantValue>()
    options.Add("fsname", VariantValue.Array([| 85uy; 0uy |]))
    options.Add("freq", VariantValue.Int32 0)
    let entry = VariantValue.Struct(VariantValue.String "fstab", options.AsVariantValue())
    test <@ convert entry = ROther "(sa{sv})" @>

[<Fact>]
let ``aay real: MountPoints`` () =
    let inner = Array<byte>([| 47uy; 0uy |])
    let outer = Array<Array<byte>>()
    outer.Add inner
    test <@ convert (outer.AsVariantValue()) = RArray [ RBytes [| 47uy; 0uy |] ] @>
