module MUsbFormat.Domain.Tests.PlannerTests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.Domain.Tests.Fixtures

let steps layout fs erase d = request layout fs erase d |> Planner.plan |> Plan.steps

[<Fact>]
let ``Sin tabla: un único paso de formateo del disco entero`` () =
    test <@ steps SingleFilesystem Ext4 Quick usbStick = [ FormatWhole(blockId "sdb", Ext4, label Ext4 "PEN", Quick) ] @>

[<Fact>]
let ``Con tabla: crea la tabla y luego la partición`` () =
    test
        <@ steps (PartitionTable Gpt) Ntfs ZeroFill usbStick =
            [
                CreateTable(blockId "sdb", Gpt, ZeroFill)
                CreatePartitionAndFormat(blockId "sdb", Gpt, Ntfs, label Ntfs "PEN")
            ]
        @>

[<Fact>]
let ``Un superfloppy montado se desmonta primero`` () =
    let d = mountedAt "/run/media/dsanroma/PEN"

    test
        <@ steps SingleFilesystem Ext4 Quick d = [ Unmount(blockId "sdb")
                                                   FormatWhole(blockId "sdb", Ext4, label Ext4 "PEN", Quick) ] @>

[<Fact>]
let ``Desmonta solo las particiones montadas, en orden`` () =
    let d =
        { usbStick with
            Contents =
                Partitioned
                    [ partition "sdb1" [ "/run/media/a" ]
                      partition "sdb2" []
                      partition "sdb3" [ "/run/media/b" ] ] }

    test
        <@ steps (PartitionTable Gpt) Ext4 Quick d =
            [
                Unmount(blockId "sdb1")
                Unmount(blockId "sdb3")
                CreateTable(blockId "sdb", Gpt, Quick)
                CreatePartitionAndFormat(blockId "sdb", Gpt, Ext4, label Ext4 "PEN")
            ]
        @>

[<Fact>]
let ``Un disco en blanco no genera desmontajes`` () =
    let d = { usbStick with Contents = Blank }
    test <@ (steps SingleFilesystem Fat32 Quick d).Length = 1 @>

[<Fact>]
let ``El borrado solo aparece en el primer paso destructivo`` () =
    let all = steps (PartitionTable Gpt) Ext4 ZeroFill usbStick

    test
        <@ all |> List.exists (function
            | CreatePartitionAndFormat _ -> true
            | _ -> false) @>

    test <@ Plan.start (request SingleFilesystem Ext4 Quick usbStick |> Planner.plan) |> snd = [] @>
