namespace MUsbFormat.Core

/// Valor D-Bus decodificado sin lanzar nunca. Lo que no se reconoce cae en ROther con su firma.
type RawValue =
    | RString of string
    | RBool of bool
    | RByte of byte
    | RUInt16 of uint16
    | RInt32 of int32
    | RUInt32 of uint32
    | RInt64 of int64
    | RUInt64 of uint64
    | RDouble of float
    | RObjectPath of string
    | RBytes of byte[]
    | RArray of RawValue list
    | ROther of signature: string

type RawProps = Map<string, RawValue>
type RawInterfaces = Map<string, RawProps>

/// Path del objeto, interfaz, propiedades.
type RawObjects = Map<string, RawInterfaces>

type DbusChange =
    | InterfacesAdded of path: string * interfaces: RawInterfaces
    | InterfacesRemoved of path: string * interfaces: string list
    | PropertiesChanged of path: string * iface: string * changed: RawProps * invalidated: string list

module Raw =

    let empty: RawObjects = Map.empty

    /// Las claves de top pisan a las de bottom.
    let private overlay (top: Map<string, 'v>) (bottom: Map<string, 'v>) : Map<string, 'v> =
        Map.fold (fun acc k v -> Map.add k v acc) bottom top

    let private removeKeys (keys: string list) (m: Map<string, 'v>) : Map<string, 'v> =
        List.fold (fun acc k -> Map.remove k acc) m keys

    /// Idempotente al reproducir: una interfaz añadida sustituye sus propiedades enteras,
    /// y un cambio sobre un path o interfaz desconocidos se ignora.
    let applyChange (dbusChange: DbusChange) (rawObjects: RawObjects) : RawObjects =

        match dbusChange with
        | InterfacesAdded (path, newRawInterfaces) ->
            if newRawInterfaces |> Map.isEmpty then
                rawObjects
            else
                let existingRawInterfaces = rawObjects |> Map.tryFind path |> Option.defaultValue Map.empty
                rawObjects |> Map.add path (overlay newRawInterfaces existingRawInterfaces)

        | InterfacesRemoved (path, removed) ->
            match Map.tryFind path rawObjects with
            | None -> rawObjects
            | Some existing ->
                let remaining = removeKeys removed existing
                if Map.isEmpty remaining
                then Map.remove path rawObjects
                else Map.add path remaining rawObjects

        | PropertiesChanged (path, iface, changed, invalidated) ->
            match Map.tryFind path rawObjects with
            | None -> rawObjects
            | Some interfaces ->
                match Map.tryFind iface interfaces with
                | None -> rawObjects
                | Some current ->
                    // Si una propiedad aparece en ambas listas, gana invalidated.
                    let updated = current |> overlay changed |> removeKeys invalidated
                    rawObjects |> Map.add path (Map.add iface updated interfaces)

    /// Aplica los cambios en orden cronológico (el primero de la lista es el más antiguo).
    let applyAll (changes: DbusChange list) (objects: RawObjects) : RawObjects =
        List.fold (fun acc change -> applyChange change acc) objects changes

/// Decodificacion tolerante: nunca lanza, lo que no encaja es None o lista vacia.
module Decode =

    let getProperty (interfaceName: string) (propertyName: string) (rawInterfaces: RawInterfaces) : RawValue option =

        rawInterfaces
        |> Map.tryFind interfaceName
        |> Option.bind (Map.tryFind propertyName)

    let asString (rawValueOption: RawValue option) : string option =

        match rawValueOption with
        | Some (RString s) -> Some s
        | _ -> None

    let asBool (rawValueOption: RawValue option) : bool option =

        match rawValueOption with
        | Some (RBool b) -> Some b
        | _ -> None

    let asInt32 (rawValueOption: RawValue option) : int option =

        match rawValueOption with
        | Some (RInt32 n) -> Some n
        | _ -> None

    let asUInt64 (rawValueOption: RawValue option) : uint64 option =

        match rawValueOption with
        | Some (RUInt64 n) -> Some n
        | Some (RUInt32 n) -> Some (uint64 n)
        | Some (RUInt16 n) -> Some (uint64 n)
        | Some (RByte n) -> Some (uint64 n)
        | Some (RInt64 n) when n >= 0L -> Some (uint64 n)
        | Some (RInt32 n) when n >= 0 -> Some (uint64 n)
        | _ -> None

    let asObjectPath (rawValueOption: RawValue option) : string option =

        match rawValueOption with
        | Some (RObjectPath p) -> Some p
        | _ -> None

    let asStrings (rawValueOption: RawValue option) : string list =

        match rawValueOption with
        | Some (RArray items) ->
            items |> List.choose (function RString s -> Some s | _ -> None)
        | _ -> []

    /// aay: un elemento por punto de montaje, con recorte defensivo del nulo final.
    let asMountPoints (rawValueOption: RawValue option) : string list =

        match rawValueOption with
        | Some (RArray rawValues) ->
            rawValues
            |> List.choose (function
                | RBytes bytes -> Some ((System.Text.Encoding.UTF8.GetString bytes).TrimEnd('\u0000'))
                | _ -> None)
            |> List.filter (fun s -> s <> "")
        | _ -> []
