namespace MUsbFormat.Domain

open FsToolkit.ErrorHandling

/// Sistemas de ficheros que UDisks puede crear aquí (Manager.SupportedFilesystems).
type Capabilities = { SupportedFs: Set<FsKind> }

module Capabilities =
    let supports (fsKind: FsKind) (capabilities: Capabilities) : bool =
        capabilities.SupportedFs.Contains fsKind

type Layout =
    | SingleFilesystem
    | PartitionTable of TableType

type RequestError =
    | UnsupportedFs of FsKind
    | InvalidLabel of LabelError list
    | MbrLimitExceeded of diskSize: Bytes
    | Fat32LimitExceeded of diskSize: Bytes

[<AutoOpen>]
module RequestTypes =

    type FormatRequest =
        private {
            Target: FormattableDisk
            Filesystem: FsKind
            VolumeLabel: Label
            Layout: Layout
            EraseMode: EraseMode
        }

    module FormatRequest =

        let private mbrLimit: Bytes = Bytes.tib 2UL
        let private fat32Limit: Bytes = Bytes.tib 2UL

        let create (capabilities: Capabilities) (target: FormattableDisk) (fsKind: FsKind) (rawLabel: string)
            (layout: Layout) (eraseMode: EraseMode) : Result<FormatRequest, RequestError list> =

            let targetSize = (FormattableDisk.disk target).Identity.Size

            let checkedSupported =
                if Capabilities.supports fsKind capabilities
                then Ok ()
                else Error [ UnsupportedFs fsKind ]

            let checkedLabel =
                Label.create fsKind rawLabel
                |> Result.mapError (fun errors -> [ InvalidLabel errors ])

            let checkedMbr =
                match layout with
                | PartitionTable Mbr when targetSize > mbrLimit -> Error [ MbrLimitExceeded targetSize ]
                | _ -> Ok ()

            let checkedFat32 =
                if fsKind = Fat32 && targetSize > fat32Limit
                then Error [ Fat32LimitExceeded targetSize ]
                else Ok ()

            validation {
                let! _ = checkedSupported
                and! label = checkedLabel
                and! _ = checkedMbr
                and! _ = checkedFat32

                return {
                    Target = target
                    Filesystem = fsKind
                    VolumeLabel = label
                    Layout = layout
                    EraseMode = eraseMode
                }
            }

        let getTarget (r: FormatRequest) : FormattableDisk = r.Target
        let getFileSystem (r: FormatRequest) : FsKind = r.Filesystem
        let getLabel (r: FormatRequest) : Label = r.VolumeLabel
        let getLayout (r: FormatRequest) : Layout = r.Layout
        let getEraseMode (r: FormatRequest) : EraseMode = r.EraseMode
