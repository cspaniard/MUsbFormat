namespace MUsbFormat.Infrastructure

open System
open Tmds.DBus.Protocol
open MUsbFormat.Core

/// Decodificacion de mensajes D-Bus a RawValue, RawObjects y DbusChange. Nunca lanza.
/// Nota: este fichero no usa el modulo Array de F# porque Tmds define un tipo Array generico.
module DbusConvert =

    /// Codigo de firma de un tipo suelto. Un contenedor vacio no revela su interior: marca de desconocido.
    let private typeCode (t: VariantValueType) : string =
        match t with
        | VariantValueType.Byte -> "y"
        | VariantValueType.Bool -> "b"
        | VariantValueType.Int16 -> "n"
        | VariantValueType.UInt16 -> "q"
        | VariantValueType.Int32 -> "i"
        | VariantValueType.UInt32 -> "u"
        | VariantValueType.Int64 -> "x"
        | VariantValueType.UInt64 -> "t"
        | VariantValueType.Double -> "d"
        | VariantValueType.String -> "s"
        | VariantValueType.ObjectPath -> "o"
        | VariantValueType.Signature -> "g"
        | VariantValueType.Variant -> "v"
        | VariantValueType.UnixFd -> "h"
        | VariantValueType.Array -> "a?"
        | VariantValueType.Struct -> "(?)"
        | VariantValueType.Dictionary -> "a{??}"
        | _ -> "?"

    /// Firma lo mas fiel posible. Exacta salvo en contenedores vacios con contenido complejo.
    let rec signatureOf (v: VariantValue) : string =
        match v.Type with
        | VariantValueType.Array ->
            let inner =
                if v.ItemType = VariantValueType.Variant then "v"
                elif v.Count > 0 then signatureOf (v.GetItem 0)
                else typeCode v.ItemType

            "a" + inner
        | VariantValueType.Struct ->
            let fields = [ for i in 0 .. v.Count - 1 -> signatureOf (v.GetItem i) ]
            "(" + String.concat "" fields + ")"
        | VariantValueType.Dictionary ->
            let keyCode, valueCode =
                if v.Count > 0 then
                    let entry = v.GetDictionaryEntry 0
                    let valueText =
                        if v.ValueType = VariantValueType.Variant then "v" else signatureOf entry.Value

                    signatureOf entry.Key, valueText
                else
                    typeCode v.KeyType, typeCode v.ValueType

            "a{" + keyCode + valueCode + "}"
        | other -> typeCode other

    /// VariantValue a RawValue. Lo no representable cae en ROther con su firma; un fallo interno, en ROther con signo de interrogacion.
    let rec ofVariant (v: VariantValue) : RawValue =
        try
            match v.Type with
            | VariantValueType.Byte -> RByte (v.GetByte())
            | VariantValueType.Bool -> RBool (v.GetBool())
            | VariantValueType.UInt16 -> RUInt16 (v.GetUInt16())
            | VariantValueType.Int32 -> RInt32 (v.GetInt32())
            | VariantValueType.UInt32 -> RUInt32 (v.GetUInt32())
            | VariantValueType.Int64 -> RInt64 (v.GetInt64())
            | VariantValueType.UInt64 -> RUInt64 (v.GetUInt64())
            | VariantValueType.Double ->
                let value = v.GetDouble()
                if Double.IsFinite value then RDouble value else ROther "d"
            | VariantValueType.String -> RString (v.GetString())
            | VariantValueType.ObjectPath -> RObjectPath (v.GetObjectPathAsString())
            | VariantValueType.Variant -> ofVariant (v.GetVariantValue())
            | VariantValueType.Array ->
                if v.ItemType = VariantValueType.Byte then
                    RBytes (v.GetArray<byte>())
                else
                    RArray [ for i in 0 .. v.Count - 1 -> ofVariant (v.GetItem i) ]
            | _ -> ROther (signatureOf v)
        with _ ->
            ROther "?"

    // ---- Capa Reader: imperativa, el Reader es un ref struct y no se puede capturar en closures ----

    /// a{sv}
    let private readProps (reader: byref<Reader>) : RawProps =
        let dictionary = reader.ReadDictionaryOfStringToVariantValue()
        dictionary |> Seq.map (fun entry -> entry.Key, ofVariant entry.Value) |> Map.ofSeq

    /// a{sa{sv}}
    let private readInterfaces (reader: byref<Reader>) : RawInterfaces =
        let mutable acc : RawInterfaces = Map.empty
        let arrayEnd = reader.ReadDictionaryStart()

        while reader.HasNext(arrayEnd) do
            let name = reader.ReadString()
            let props = readProps &reader
            acc <- Map.add name props acc

        acc

    /// a{oa{sa{sv}}}
    let private readObjects (reader: byref<Reader>) : RawObjects =
        let mutable acc : RawObjects = Map.empty
        let arrayEnd = reader.ReadDictionaryStart()

        while reader.HasNext(arrayEnd) do
            let path = reader.ReadObjectPathAsString()
            let interfaces = readInterfaces &reader
            acc <- Map.add path interfaces acc

        acc

    let private objectsSignature = "a{oa{sa{sv}}}"

    /// Respuesta de ObjectManager.GetManagedObjects.
    let readManagedObjects (message: Message) (_state: obj) : Result<RawObjects, ReadError> =
        try
            if message.SignatureAsString <> objectsSignature then
                Error (Unavailable $"Firma inesperada en GetManagedObjects: %s{message.SignatureAsString}")
            else
                let mutable reader = message.GetBodyReader()
                Ok (readObjects &reader)
        with ex ->
            Error (Unavailable $"No se pudo decodificar GetManagedObjects: %s{ex.Message}")

    /// InterfacesAdded, InterfacesRemoved y PropertiesChanged de UDisks2.
    let readSignal (message: Message) (_state: obj) : Result<DbusChange, ReadError> =
        try
            match message.InterfaceAsString, message.MemberAsString, message.SignatureAsString with
            | "org.freedesktop.DBus.ObjectManager", "InterfacesAdded", "oa{sa{sv}}" ->
                let mutable reader = message.GetBodyReader()
                let path = reader.ReadObjectPathAsString()
                let interfaces = readInterfaces &reader
                Ok (InterfacesAdded (path, interfaces))
            | "org.freedesktop.DBus.ObjectManager", "InterfacesRemoved", "oas" ->
                let mutable reader = message.GetBodyReader()
                let path = reader.ReadObjectPathAsString()
                let removed = reader.ReadArrayOfString() |> List.ofSeq
                Ok (InterfacesRemoved (path, removed))
            | "org.freedesktop.DBus.Properties", "PropertiesChanged", "sa{sv}as" ->
                let mutable reader = message.GetBodyReader()
                let iface = reader.ReadString()
                let changed = readProps &reader
                let invalidated = reader.ReadArrayOfString() |> List.ofSeq
                Ok (PropertiesChanged (message.PathAsString, iface, changed, invalidated))
            | iface, memberName, signature ->
                Error (Unavailable $"Evento D-Bus no reconocido: %s{iface}.%s{memberName} (%s{signature})")
        with ex ->
            Error (Unavailable $"No se pudo decodificar el evento D-Bus: %s{ex.Message}")

    /// Delegados listos para CallMethodAsync y AddMatchAsync.
    let managedObjectsReader : MessageValueReader<Result<RawObjects, ReadError>> =
        MessageValueReader<_>(readManagedObjects)

    let signalReader : MessageValueReader<Result<DbusChange, ReadError>> =
        MessageValueReader<_>(readSignal)
