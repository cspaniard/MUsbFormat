module MUsbFormat.Domain.Tests.RevalidateTests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.Domain.Tests.Fixtures

let plan = request SingleFilesystem Ext4 Quick usbStick |> Planner.plan

let revalidate current = Plan.revalidate current plan |> Result.map (fun _ -> ())

[<Fact>]
let ``El mismo disco sin cambios pasa`` () =
    test <@ revalidate [ usbStick ] = Ok() @>

[<Fact>]
let ``Si el disco ya no está, DiskGone`` () =
    test <@ revalidate [] = Error DiskGone @>
    test <@ revalidate [ { usbStick with Block = blockId "sdc" } ] = Error DiskGone @>

[<Fact>]
let ``Otro dispositivo en el mismo bloque es IdentityChanged`` () =
    let other = { usbStick with Identity = { usbStick.Identity with Serial = "999" } }
    test <@ revalidate [ other ] = Error IdentityChanged @>
    test <@ revalidate [ usbStick |> withSize (Bytes.gib 32UL) ] = Error IdentityChanged @>

[<Fact>]
let ``Si cambian los montajes, ContentsChanged`` () =
    test <@ revalidate [ mountedAt "/run/media/dsanroma/PEN" ] = Error ContentsChanged @>

[<Fact>]
let ``Si deja de ser elegible con el mismo contenido, NoLongerEligible`` () =
    test <@ revalidate [ { usbStick with ReadOnly = true } ] = Error(NoLongerEligible [ WriteProtected ]) @>
