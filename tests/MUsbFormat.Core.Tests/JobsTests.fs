namespace MUsbFormat.Core.Tests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.Core

module JobsTests =

    let private diskPath = "/org/freedesktop/UDisks2/block_devices/sda"
    let private disk = BlockId.create diskPath |> Option.get

    let private job (target: string) (operation: string) (valid: bool) (progress: float) (endMicros: uint64) (rate: uint64) : RawInterfaces =
        Map.ofList [ "org.freedesktop.UDisks2.Job",
                     Map.ofList [ "Objects", RArray [ RObjectPath target ]
                                  "Operation", RString operation
                                  "ProgressValid", RBool valid
                                  "Progress", RDouble progress
                                  "ExpectedEndTime", RUInt64 endMicros
                                  "Rate", RUInt64 rate ] ]

    let private jobPath (n: int) = $"/org/freedesktop/UDisks2/jobs/%d{n}"

    [<Fact>]
    let ``borrado con ceros con valores reales`` () =
        let objects = Map.ofList [ jobPath 49, job diskPath "format-erase" true 0.00254147 1796490964438659UL 15333703UL ]

        test <@ Jobs.latest disk objects =
                    Some { JobPath = jobPath 49
                           JobOperation = "format-erase"
                           JobCancelable = false
                           JobFraction = Some 0.00254147
                           JobEndsAtMicros = Some 1796490964438659UL
                           JobBytesPerSecond = Some 15333703UL } @>

    [<Fact>]
    let ``al principio no hay ETA ni velocidad`` () =
        let objects = Map.ofList [ jobPath 49, job diskPath "format-erase" true 0.000508294 0UL 0UL ]
        let info = Jobs.latest disk objects |> Option.get
        test <@ info.JobFraction = Some 0.000508294 @>
        test <@ info.JobEndsAtMicros = None && info.JobBytesPerSecond = None @>

    [<Fact>]
    let ``mkfs sin ProgressValid no tiene fraccion`` () =
        let objects = Map.ofList [ jobPath 47, job diskPath "format-mkfs" false 0.0 0UL 0UL ]
        test <@ (Jobs.latest disk objects |> Option.get).JobFraction = None @>

    [<Fact>]
    let ``un job sobre una particion del disco cuenta, uno de otro disco no`` () =
        let partition = Map.ofList [ "org.freedesktop.UDisks2.Partition", Map.ofList [ "Table", RObjectPath diskPath ] ]
        let objects =
            Map.ofList [ "/org/freedesktop/UDisks2/block_devices/sda1", partition
                         jobPath 47, job "/org/freedesktop/UDisks2/block_devices/sda1" "format-mkfs" false 0.0 0UL 0UL
                         jobPath 48, job "/org/freedesktop/UDisks2/block_devices/sdb" "format-erase" true 0.5 0UL 0UL ]

        test <@ (Jobs.forDisk disk objects |> List.map _.JobOperation) = [ "format-mkfs" ] @>

    [<Fact>]
    let ``latest ordena por numero de job y no por texto`` () =
        let objects =
            Map.ofList [ jobPath 9, job diskPath "partition-create" false 0.0 0UL 0UL
                         jobPath 10, job diskPath "format-mkfs" false 0.0 0UL 0UL ]

        test <@ (Jobs.latest disk objects |> Option.get).JobOperation = "format-mkfs" @>

    [<Fact>]
    let ``Cancelable se lee del job`` () =
        let cancelable =
            job diskPath "format-erase" true 0.1 0UL 0UL
            |> Map.map (fun _ props -> Map.add "Cancelable" (RBool true) props)

        let info = Jobs.latest disk (Map.ofList [ jobPath 49, cancelable ]) |> Option.get
        test <@ info.JobCancelable && info.JobPath = jobPath 49 @>
