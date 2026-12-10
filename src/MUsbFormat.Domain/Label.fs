namespace MUsbFormat.Domain

open System
open System.Text
open FsToolkit.ErrorHandling

type LengthUnit =
    | Utf16Units
    | Utf8Bytes

type LabelError =
    | TooLong of max: int * actual: int * measuredIn: LengthUnit
    | ForbiddenChars of char list

[<AutoOpen>]
module FsSpecTypes =

    type FsSpec = {
        MaxLength: int
        MeasuredIn: LengthUnit
        Forbidden: Set<char>
        AsciiOnly: bool
        Uppercase: bool
    }

    module FsSpec =
        let private winForbidden = set [ '"'; '*'; '/'; ':'; '<'; '>'; '?'; '\\'; '|' ]

        let private fatForbidden =
            set [ '"'; '*'; '+'; ','; '.'; '/'; ':'; ';'; '<'; '='; '>'; '?'; '['; '\\'; ']'; '|' ]

        let ofFs (fsKind: FsKind) : FsSpec =
            match fsKind with
            | Fat32 -> {
                    MaxLength = 11
                    MeasuredIn = Utf16Units
                    Forbidden = fatForbidden
                    AsciiOnly = true
                    Uppercase = true
                }
            | ExFat -> {
                    MaxLength = 11
                    MeasuredIn = Utf16Units
                    Forbidden = winForbidden
                    AsciiOnly = false
                    Uppercase = false
                }
            | Ntfs -> {
                    MaxLength = 32
                    MeasuredIn = Utf16Units
                    Forbidden = winForbidden
                    AsciiOnly = false
                    Uppercase = false
                }
            | Ext4 -> {
                    MaxLength = 16
                    MeasuredIn = Utf8Bytes
                    Forbidden = Set.empty
                    AsciiOnly = false
                    Uppercase = false
                }

[<AutoOpen>]
module LabelTypes =

    type Label = private { ForFs: FsKind; Value: string }

    module Label =

        let private measure (unitOf: LengthUnit) (s: string) =
            match unitOf with
            | Utf16Units -> s.Length
            | Utf8Bytes -> Encoding.UTF8.GetByteCount s

        /// Normaliza (FAT32 pasa a mayúsculas) y valida, acumulando todos los errores.
        let create (fs: FsKind) (input: string) : Result<Label, LabelError list> =
            let fsSpec = FsSpec.ofFs fs
            let raw = input |> Option.ofObj |> Option.defaultValue ""
            let labelText = if fsSpec.Uppercase then raw.ToUpperInvariant() else raw

            let checkLength =
                let actualLength = labelText |> measure fsSpec.MeasuredIn

                if actualLength <= fsSpec.MaxLength
                then Ok ()
                else Error [ TooLong (fsSpec.MaxLength, actualLength, fsSpec.MeasuredIn) ]

            let checkChars =
                let badCharsList =
                    labelText
                    |> Seq.filter (fun c ->
                        Char.IsControl c
                        || fsSpec.Forbidden.Contains c
                        || (fsSpec.AsciiOnly && int c > 127))
                    |> Seq.distinct
                    |> Seq.sort
                    |> List.ofSeq

                if badCharsList |> List.isEmpty
                then Ok ()
                else Error [ ForbiddenChars badCharsList ]

            validation {
                let! _ = checkLength
                and! _ = checkChars
                return { ForFs = fs; Value = labelText } : Label
            }

        let text (l: Label) : string = l.Value
        let forFs (l: Label) : FsKind = l.ForFs
