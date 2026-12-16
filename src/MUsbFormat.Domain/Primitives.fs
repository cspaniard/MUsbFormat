namespace MUsbFormat.Domain

open System

[<AutoOpen>]
module BytesTypes =

    type Bytes = private Bytes of uint64

    module Bytes =
        let zero: Bytes = Bytes 0UL
        let ofUInt64 (n: uint64) : Bytes = Bytes n
        let value (Bytes n) : uint64 = n
        let kib (n: uint64) = Bytes(n * 1024UL)
        let mib (n: uint64) = Bytes(n * 1024UL * 1024UL)
        let gib (n: uint64) = Bytes(n * 1024UL * 1024UL * 1024UL)
        let tib (n: uint64) = Bytes(n * 1024UL * 1024UL * 1024UL * 1024UL)

[<AutoOpen>]
module BlockIdTypes =

    type BlockId = private BlockId of string

    module BlockId =
        let create (stringValue: string) : BlockId option =
            if String.IsNullOrWhiteSpace stringValue then None else Some (BlockId stringValue)

        let value (BlockId (stringValue: string)) : string = stringValue

[<AutoOpen>]
module DriveIdTypes =

    type DriveId = private DriveId of string

    module DriveId =
        let create (stringValue: string) : DriveId option =
            if String.IsNullOrWhiteSpace stringValue then None else Some (DriveId stringValue)

        let value (DriveId (stringValue: string)) : string = stringValue

type FsKind =
    | Fat32
    | ExFat
    | Ntfs
    | Ext4

module FsKind =
    let all: FsKind list = [ Fat32; ExFat; Ntfs; Ext4 ]

type TableType =
    | Mbr
    | Gpt

type EraseMode =
    | Quick
    | ZeroFill
