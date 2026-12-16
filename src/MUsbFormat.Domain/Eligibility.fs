namespace MUsbFormat.Domain

open System

type Ineligible =
    | SystemDisk
    | ProtectedMount of path: string
    | WriteProtected
    | NotPenDrive
    | NoMedia
    | ZeroSize

[<AutoOpen>]
module EligibilityTypes =
    /// Solo Eligibility.check puede producirlo.
    type FormattableDisk = private FormattableDisk of Disk

    module FormattableDisk =
        let disk (FormattableDisk (disk: Disk)) : Disk = disk

    module Eligibility =

        let protectedRoots =
            set [ "/boot"; "/efi"; "/home"; "/usr"; "/var"; "/etc"; "/opt"; "/srv"; "/root" ]

        let isProtectedPath (path: string) : bool =
            let cleanPath =
                match path.TrimEnd '/' with
                | "" -> "/"
                | t -> t

            cleanPath = "/"
            || protectedRoots
               |> Set.exists (fun r -> cleanPath = r || cleanPath.StartsWith(r + "/", StringComparison.Ordinal))

        let private isExternal (disk: Disk) : bool =
            disk.Removable
            || (match disk.Bus with
                | Usb | Mmc -> true
                | Ata | Nvme | OtherBus _ -> false)

        /// Heuristica sin verificar contra un disco USB externo real.
        let isPenDrive (disk: Disk) : bool =
            disk.Bus = Usb
            && disk.Removable
            && disk.RotationRate <= 0
            && (disk.MediaKind = "thumb" || disk.MediaKind = "")

        /// Cada regla devuelve los motivos de rechazo que detecta. El orden de la lista es el de los errores.
        let private rules: (Disk -> Ineligible list) list =

            [
                fun disk -> if disk.HintSystem then [ SystemDisk ] else []
                fun disk ->
                    Disk.mountPoints disk
                    |> List.filter isProtectedPath
                    |> List.map ProtectedMount
                fun disk -> if disk.ReadOnly then [ WriteProtected ] else []
                fun disk -> if disk.MediaAvailable then [] else [ NoMedia ]
                fun disk -> if disk.Identity.Size = Bytes.zero then [ ZeroSize ] else []
                fun disk -> if isPenDrive disk then [] else [ NotPenDrive ]
            ]

        let check (disk: Disk) : Result<FormattableDisk, Ineligible list> =

            match rules |> List.collect (fun rule -> rule disk) with
            | [] -> Ok (FormattableDisk disk)
            | problems -> Error problems
