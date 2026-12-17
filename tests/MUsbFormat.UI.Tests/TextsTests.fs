namespace MUsbFormat.UI.Tests

open Xunit
open Swensen.Unquote
open MUsbFormat.Domain
open MUsbFormat.UI

module TextsTests =

    let private blockId (path: string) : BlockId = BlockId.create path |> Option.get

    let private makeLabel (fs: FsKind) (text: string) : Label =
        match Label.create fs text with
        | Ok label -> label
        | Error errors -> failwith $"%A{errors}"

    let private penDisk () : Disk =
        { Block = blockId "/b/sda"
          Identity =
            { Drive = (DriveId.create "/d/k" |> Option.get)
              Vendor = "Kingston"
              Model = "DataTraveler 3.0"
              Serial = ""
              Size = Bytes.ofUInt64 30943995904UL }
          Bus = Usb
          Removable = true
          HintSystem = false
          ReadOnly = false
          MediaAvailable = true
          MediaKind = "thumb"
          RotationRate = -1
          Contents = Blank }

    [<Fact>]
    let ``size en bytes sin decimales`` () =
        test <@ Texts.size (Bytes.ofUInt64 512UL) = "512 B" @>

    [<Fact>]
    let ``size con coma decimal y unidad binaria`` () =
        test <@ Texts.size (Bytes.ofUInt64 1536UL) = "1,5 KiB" @>
        test <@ Texts.size (Bytes.mib 512UL) = "512,0 MiB" @>
        test <@ Texts.size (Bytes.tib 2UL) = "2,0 TiB" @>

    [<Fact>]
    let ``size del pen real`` () =
        test <@ Texts.size (Bytes.ofUInt64 30943995904UL) = "28,8 GiB" @>

    [<Fact>]
    let ``fsTypeName muestra sin formato para Unrecognized vacio`` () =
        test <@ Texts.fsTypeName (Unrecognized "") = "sin formato" @>
        test <@ Texts.fsTypeName (Unrecognized "btrfs") = "btrfs" @>
        test <@ Texts.fsTypeName (Known ExFat) = "exFAT" @>

    [<Fact>]
    let ``fsInfo incluye la etiqueta solo si existe`` () =
        let withLabel = { Kind = Known ExFat; FsLabel = "David"; MountPoints = [] }
        test <@ Texts.fsInfo withLabel = "exFAT «David»" @>
        test <@ Texts.fsInfo { withLabel with FsLabel = "" } = "exFAT" @>

    [<Fact>]
    let ``contentLines describe cada particion`` () =
        let partition =
            { Id = blockId "/p/sda1"
              Length = Bytes.gib 28UL
              FsInfo = Some { Kind = Known ExFat; FsLabel = "David"; MountPoints = [] } }

        test <@ Texts.contentLines (Partitioned [ partition ]) = [ "28,0 GiB: exFAT «David»" ] @>
        test <@ Texts.contentLines (Partitioned [ { partition with FsInfo = None } ]) = [ "28,0 GiB: sin formato" ] @>
        test <@ Texts.contentLines (Partitioned []) = [ "Tabla de particiones vacía" ] @>
        test <@ Texts.contentLines Blank = [ "Sin particiones ni sistema de archivos" ] @>

    [<Fact>]
    let ``diskName une fabricante modelo y tamano`` () =
        let disk =
            { Block = blockId "/b/sda"
              Identity =
                { Drive = (DriveId.create "/d/k" |> Option.get)
                  Vendor = "Kingston"
                  Model = "DataTraveler 3.0"
                  Serial = ""
                  Size = Bytes.ofUInt64 30943995904UL }
              Bus = Usb
              Removable = true
              HintSystem = false
              ReadOnly = false
              MediaAvailable = true
              MediaKind = "thumb"
              RotationRate = -1
              Contents = Blank }

        test <@ Texts.diskName disk = "Kingston DataTraveler 3.0 (28,8 GiB)" @>

        let anonymous = { disk with Identity = { disk.Identity with Vendor = ""; Model = " " } }
        test <@ Texts.diskName anonymous = "Dispositivo USB (28,8 GiB)" @>

    [<Fact>]
    let ``ineligible cubre el motivo de pen drive y la ruta protegida`` () =
        test <@ Texts.ineligible NotPenDrive = "No es un pen drive USB." @>
        test <@ Texts.ineligible (ProtectedMount "/boot") = "Contiene una ruta protegida montada: /boot." @>
        test <@ Texts.ineligible ZeroSize = "No se pudo leer el tamaño del disco." @>

    [<Fact>]
    let ``labelError distingue caracteres y bytes`` () =
        test <@ Texts.labelError (TooLong (11, 15, Utf16Units)) = "La etiqueta tiene 15 caracteres y el máximo es 11." @>
        test <@ Texts.labelError (TooLong (16, 20, Utf8Bytes)) = "La etiqueta ocupa 20 bytes y el máximo es 16 bytes." @>

    [<Fact>]
    let ``labelError lista los caracteres prohibidos y nombra los de control`` () =
        test <@ Texts.labelError (ForbiddenChars [ '*'; '?' ]) = "La etiqueta contiene caracteres no permitidos: * ?" @>
        test <@ Texts.labelError (ForbiddenChars [ '\n' ]) = "La etiqueta contiene caracteres no permitidos: U+000A" @>

    [<Fact>]
    let ``requestError junta los errores de etiqueta`` () =
        let text = Texts.requestError (InvalidLabel [ TooLong (11, 12, Utf16Units); ForbiddenChars [ '*' ] ])
        test <@ text.Contains "máximo es 11" && text.Contains "*" @>

    [<Fact>]
    let ``requestError menciona el tamano del disco`` () =
        test <@ (Texts.requestError (MbrLimitExceeded (Bytes.tib 4UL))).Contains "4,0 TiB" @>

    [<Fact>]
    let ``step describe cada paso`` () =
        let disk = blockId "/b/sda"
        let label = makeLabel Ext4 "DATOS"
        test <@ Texts.step (Unmount disk) = "Desmontar volúmenes" @>
        test <@ Texts.step (CreateTable (disk, Gpt, Quick)) = "Crear tabla de particiones GPT" @>
        test <@ Texts.step (CreateTable (disk, Mbr, ZeroFill)) = "Crear tabla de particiones MBR y sobrescribir con ceros" @>
        test <@ Texts.step (CreatePartitionAndFormat (disk, Gpt, Ext4, label)) = "Crear partición y formatear como ext4" @>
        test <@ Texts.step (FormatWhole (disk, Ext4, label, Quick)) = "Formatear todo el disco como ext4" @>

    [<Fact>]
    let ``formatError de un paso fallido incluye el paso y el motivo`` () =
        let error = StepFailed (Unmount (blockId "/b/sda1"), DeviceBusy)
        test <@ Texts.formatError error = $"Falló «Desmontar volúmenes»: {Texts.stepError DeviceBusy}" @>

    [<Fact>]
    let ``el detalle tecnico existe para Failed e InvalidObjectPath`` () =
        let unmount = Unmount (blockId "/b/sda1")
        test <@ Texts.formatErrorDetailOption (StepFailed (unmount, Failed "boom")) = Some "boom" @>
        test <@ Texts.formatErrorDetailOption (StepFailed (unmount, InvalidObjectPath "sda")) = Some "sda" @>
        test <@ Texts.formatErrorDetailOption (StepFailed (unmount, DeviceBusy)) = None @>
        test <@ Texts.formatErrorDetailOption (Stale DiskGone) = None @>

    [<Fact>]
    let ``invalidObjectPath muestra la ruta`` () =
        test <@ Texts.stepError (InvalidObjectPath "sda") = "Ruta de objeto no válida: sda" @>

    [<Fact>]
    let ``percent con coma y recorte`` () =
        test <@ Texts.percent 0.000508294 = "0,1 %" @>
        test <@ Texts.percent 0.5 = "50,0 %" @>
        test <@ Texts.percent 1.2 = "100,0 %" @>
        test <@ Texts.percent -0.3 = "0,0 %" @>

    [<Fact>]
    let ``rate usa unidades binarias`` () =
        test <@ Texts.rate 15333703UL = "14,6 MiB/s" @>

    [<Fact>]
    let ``endsAtOption convierte el ExpectedEndTime real a hora local`` () =
        test <@ Texts.endsAtOption (System.TimeSpan.FromHours 1.0) 1796490964438659UL = Some "05/12 18:16" @>
        test <@ Texts.endsAtOption System.TimeSpan.Zero System.UInt64.MaxValue = None @>

    [<Fact>]
    let ``microsToInstantOption rechaza los valores fuera del rango representable`` () =
        test <@ Texts.microsToInstantOption 0UL = Some System.DateTimeOffset.UnixEpoch @>
        test <@ Texts.microsToInstantOption 253402300800000000UL = None @>
        test <@ Texts.microsToInstantOption System.UInt64.MaxValue = None @>

    [<Fact>]
    let ``readError muestra el detalle tecnico aparte`` () =
        let error = MUsbFormat.Core.Unavailable "boom"
        test <@ Texts.readErrorDetailOption error = Some "boom" @>
        test <@ not ((Texts.readError error).Contains "boom") @>

    [<Fact>]
    let ``penOption anade los motivos solo si hay problemas`` () =
        let disk = penDisk ()
        test <@ Texts.penOption disk [] = Texts.diskLabel disk @>
        test <@ (Texts.penOption disk [ WriteProtected ]).Contains "protegido contra escritura" @>

    [<Fact>]
    let ``deviceName sale del final del object path`` () =
        test <@ Texts.deviceName (penDisk ()) = "/dev/sda" @>

    [<Fact>]
    let ``diskLabel une nombre tamano y dispositivo`` () =
        test <@ Texts.diskLabel (penDisk ()) = "Kingston DataTraveler 3.0 (28,8 GiB) · /dev/sda" @>

    [<Fact>]
    let ``labelProblems valida en vivo`` () =
        test <@ Texts.labelProblems ExFat "ABC" = [] @>
        test <@ (Texts.labelProblems ExFat "ABCDEFGHIJKL").Length = 1 @>
        test <@ Texts.labelProblems Fat32 "a*b" = [ Texts.labelError (ForbiddenChars [ '*' ]) ] @>

    [<Fact>]
    let ``failureNote solo avisa de cambios si un paso de escritura fallo`` () =
        let unmount = Unmount (blockId "/b/sda1")
        let table = CreateTable (blockId "/b/sda", Gpt, Quick)
        test <@ Texts.failureNote (Stale DiskGone) = "No se ha modificado nada en el pen drive." @>
        test <@ Texts.failureNote (StepFailed (unmount, DeviceBusy)) = "No se ha modificado nada en el pen drive." @>
        test <@ (Texts.failureNote (StepFailed (table, DeviceGone))).Contains "puede haber quedado" @>

    [<Fact>]
    let ``planSummary describe el resultado del plan`` () =
        let target =
            match Eligibility.check (penDisk ()) with
            | Ok t -> t
            | Error e -> failwith $"%A{e}"

        let caps = { SupportedFs = Set.ofList FsKind.all }

        let request =
            match FormatRequest.create caps target Fat32 "usb" (PartitionTable Gpt) Quick with
            | Ok r -> r
            | Error e -> failwith $"%A{e}"

        test <@ Texts.planSummary (Planner.plan request) =
                    [ "Sistema de archivos: FAT32"
                      "Tabla de particiones: GPT"
                      "Etiqueta: USB"
                      "Borrado: Borrado rápido" ] @>

    [<Fact>]
    let ``diskLabel incluye las etiquetas de volumen sin repetir`` () =
        let info = { Kind = Known ExFat; FsLabel = "David"; MountPoints = [] }
        let partition n = { Id = blockId $"/b/sda{n}"; Length = Bytes.gib 1UL; FsInfo = Some info }
        let disk = { penDisk () with Contents = Partitioned [ partition 1; partition 2 ] }
        test <@ Texts.diskLabel disk = "Kingston DataTraveler 3.0 (28,8 GiB) · «David» · /dev/sda" @>

    [<Fact>]
    let ``una cancelacion se distingue de un fallo`` () =
        let table = CreateTable (blockId "/b/sda", Gpt, ZeroFill)
        test <@ Texts.isCancelled (StepFailed (table, Cancelled)) @>
        test <@ not (Texts.isCancelled (StepFailed (table, DeviceGone))) @>
        test <@ (Texts.failureNote (StepFailed (table, Cancelled))).Contains "volver a formatearlo" @>
