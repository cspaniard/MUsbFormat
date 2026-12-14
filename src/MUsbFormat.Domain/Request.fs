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

        let private limit: Bytes = Bytes.tib 2UL

        let create (capabilities: Capabilities) (target: FormattableDisk) (fsKind: FsKind) (rawLabel: string)
            (layout: Layout) (eraseMode: EraseMode) : Result<FormatRequest, RequestError list> =

            let targetSize = (FormattableDisk.disk target).Identity.Size

            let checkSupported =
                if Capabilities.supports fsKind capabilities
                then Ok ()
                else Error [ UnsupportedFs fsKind ]

            let _createLabel (fsKind: FsKind) (rawLabel: string) : Result<Label,RequestError list> =
                Label.create fsKind rawLabel
                |> Result.mapError (fun errors -> [ InvalidLabel errors ])

            let createLabel = _createLabel fsKind

            let checkMbr =
                match layout with
                | PartitionTable Mbr when targetSize > limit -> Error [ MbrLimitExceeded targetSize ]
                | _ -> Ok ()

            let checkFat32 =
                if fsKind = Fat32 && targetSize > limit
                then Error [ Fat32LimitExceeded targetSize ]
                else Ok ()

            validation {
                let! _ = checkSupported
                and! label = createLabel rawLabel
                and! _ = checkMbr
                and! _ = checkFat32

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
        let layout (r: FormatRequest) : Layout = r.Layout
        let getEraseMode (r: FormatRequest) : EraseMode = r.EraseMode
