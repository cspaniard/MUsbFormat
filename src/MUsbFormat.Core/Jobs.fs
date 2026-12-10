namespace MUsbFormat.Core

open System
open MUsbFormat.Domain

/// Progreso de un Job de UDisks2. None significa que el dato aun no esta disponible.
type JobInfo =
    { JobPath: string
      JobOperation: string
      JobCancelable: bool
      JobFraction: float option
      JobEndsAtMicros: uint64 option
      JobBytesPerSecond: uint64 option }

module Jobs =

    let private jobIface = "org.freedesktop.UDisks2.Job"
    let private partitionIface = "org.freedesktop.UDisks2.Partition"
    let private jobsPrefix = "/org/freedesktop/UDisks2/jobs/"

    let private jobProp (name: string) (ifaces: RawInterfaces) : RawValue option =
        ifaces |> Map.tryFind jobIface |> Option.bind (Map.tryFind name)

    /// Acepta RObjectPath y RString por si el decodificador de ao no es el esperado.
    let private objectPaths (value: RawValue option) : string list =
        match value with
        | Some (RArray items) ->
            items |> List.choose (function RObjectPath p -> Some p | RString p -> Some p | _ -> None)
        | _ -> []

    /// 0 significa "sin dato" en Rate y ExpectedEndTime.
    let private positive (value: RawValue option) : uint64 option =
        match value with
        | Some (RUInt64 n) when n > 0UL -> Some n
        | _ -> None

    let private fraction (ifaces: RawInterfaces) : float option =
        match jobProp "ProgressValid" ifaces, jobProp "Progress" ifaces with
        | Some (RBool true), Some (RDouble value) when Double.IsFinite value -> Some (max 0.0 (min 1.0 value))
        | _ -> None

    let private toInfo (path: string) (ifaces: RawInterfaces) : JobInfo =
        { JobPath = path
          JobOperation =
            match jobProp "Operation" ifaces with
            | Some (RString name) -> name
            | _ -> ""
          JobCancelable =
            (match jobProp "Cancelable" ifaces with
             | Some (RBool value) -> value
             | _ -> false)
          JobFraction = fraction ifaces
          JobEndsAtMicros = positive (jobProp "ExpectedEndTime" ifaces)
          JobBytesPerSecond = positive (jobProp "Rate" ifaces) }

    /// Particiones cuyo Partition.Table apunta al disco (comparacion exacta, no por prefijo).
    let private partitionPaths (diskPath: string) (objects: RawObjects) : string list =
        objects
        |> Map.toList
        |> List.choose (fun (path, ifaces) ->
            match ifaces |> Map.tryFind partitionIface |> Option.bind (Map.tryFind "Table") with
            | Some (RObjectPath table) when table = diskPath -> Some path
            | _ -> None)

    let private jobNumber (path: string) : uint64 =
        match UInt64.TryParse (path.Substring (path.LastIndexOf '/' + 1)) with
        | true, n -> n
        | _ -> 0UL

    /// Jobs que afectan al disco o a sus particiones, de menor a mayor numero de job.
    let forDisk (disk: BlockId) (objects: RawObjects) : JobInfo list =
        let diskPath = BlockId.value disk
        let related = Set.ofList (diskPath :: partitionPaths diskPath objects)

        objects
        |> Map.toList
        |> List.filter (fun (path, ifaces) ->
            path.StartsWith (jobsPrefix, StringComparison.Ordinal)
            && Map.containsKey jobIface ifaces
            && (jobProp "Objects" ifaces |> objectPaths |> List.exists related.Contains))
        |> List.sortBy (fun (path, _) -> jobNumber path)
        |> List.map (fun (path, ifaces) -> toInfo path ifaces)

    /// El job mas reciente que afecta al disco.
    let latest (disk: BlockId) (objects: RawObjects) : JobInfo option =
        forDisk disk objects |> List.tryLast
