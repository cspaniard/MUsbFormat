namespace MUsbFormat.Core.Tests

open Xunit
open Swensen.Unquote
open MUsbFormat.Core

module RawTests =

    let private blockIface = "org.freedesktop.UDisks2.Block"
    let private fsIface = "org.freedesktop.UDisks2.Filesystem"
    let private partIface = "org.freedesktop.UDisks2.Partition"
    let private sda1 = "/org/freedesktop/UDisks2/block_devices/sda1"
    let private sda2 = "/org/freedesktop/UDisks2/block_devices/sda2"
    let private nowhere = "/org/freedesktop/UDisks2/block_devices/nowhere"

    // aay: un elemento por punto de montaje, con nulo final como lo entrega D-Bus
    let private mountPoints (paths: string list) : RawValue =
        paths
        |> List.map (fun p -> RBytes (Array.append (System.Text.Encoding.UTF8.GetBytes p) [| 0uy |]))
        |> RArray

    let private props (kvs: (string * RawValue) list) : RawProps = Map.ofList kvs

    let private partitionObject : RawInterfaces =
        Map.ofList [
            blockIface, props [ "IdLabel", RString "PTW_1"; "IdType", RString "ntfs" ]
            fsIface, props [ "MountPoints", mountPoints [] ]
            partIface, props [ "Number", RUInt32 1u ]
        ]

    let private baseObjects : RawObjects = Map.ofList [ sda1, partitionObject ]

    let private changeMounts (path: string) (mps: string list) =
        PropertiesChanged (path, fsIface, props [ "MountPoints", mountPoints mps ], [])

    [<Fact>]
    let ``InterfacesAdded crea el path`` () =
        let added = Map.ofList [ blockIface, props [ "IdLabel", RString "A" ] ]
        let result = Raw.applyChange (InterfacesAdded (sda2, added)) baseObjects
        test <@ Map.tryFind sda2 result = Some added @>
        test <@ Map.containsKey sda1 result @>

    [<Fact>]
    let ``InterfacesAdded sobre path existente conserva las otras interfaces`` () =
        let added = Map.ofList [ fsIface, props [ "MountPoints", mountPoints [ "/run/media/x" ] ] ]
        let result = Raw.applyChange (InterfacesAdded (sda1, added)) baseObjects
        let after = Map.find sda1 result
        test <@ Map.containsKey blockIface after @>
        test <@ Map.containsKey partIface after @>
        test <@ Map.find fsIface after = Map.find fsIface added @>

    [<Fact>]
    let ``InterfacesAdded sustituye las propiedades de la interfaz, no las fusiona`` () =
        let added = Map.ofList [ blockIface, props [ "IdLabel", RString "NUEVA" ] ]
        let result = Raw.applyChange (InterfacesAdded (sda1, added)) baseObjects
        let blockProps = result |> Map.find sda1 |> Map.find blockIface
        test <@ blockProps = props [ "IdLabel", RString "NUEVA" ] @>

    [<Fact>]
    let ``InterfacesAdded vacio no crea el path`` () =
        let result = Raw.applyChange (InterfacesAdded (sda2, Map.empty)) baseObjects
        test <@ result = baseObjects @>

    [<Fact>]
    let ``InterfacesRemoved quita solo las interfaces indicadas`` () =
        let result = Raw.applyChange (InterfacesRemoved (sda1, [ fsIface ])) baseObjects
        let after = Map.find sda1 result
        test <@ not (Map.containsKey fsIface after) @>
        test <@ Map.containsKey blockIface after @>

    [<Fact>]
    let ``InterfacesRemoved que vacia el path lo elimina`` () =
        let result =
            Raw.applyChange (InterfacesRemoved (sda1, [ blockIface; fsIface; partIface ])) baseObjects
        test <@ not (Map.containsKey sda1 result) @>

    [<Fact>]
    let ``InterfacesRemoved sobre path desconocido no hace nada`` () =
        let result = Raw.applyChange (InterfacesRemoved (nowhere, [ fsIface ])) baseObjects
        test <@ result = baseObjects @>

    [<Fact>]
    let ``PropertiesChanged de MountPoints refleja montar y desmontar`` () =
        let mounted = Raw.applyChange (changeMounts sda1 [ "/run/media/dsanroma/PTW_1" ]) baseObjects
        let mountedValue = mounted |> Map.find sda1 |> Map.find fsIface |> Map.find "MountPoints"
        test <@ mountedValue = mountPoints [ "/run/media/dsanroma/PTW_1" ] @>

        let unmounted = Raw.applyChange (changeMounts sda1 []) mounted
        test <@ unmounted = baseObjects @>

    [<Fact>]
    let ``PropertiesChanged anade propiedades nuevas y conserva las demas`` () =
        let change = PropertiesChanged (sda1, blockIface, props [ "IdVersion", RString "3.1" ], [])
        let blockProps = Raw.applyChange change baseObjects |> Map.find sda1 |> Map.find blockIface
        test <@ blockProps = props [ "IdLabel", RString "PTW_1"; "IdType", RString "ntfs"; "IdVersion", RString "3.1" ] @>

    [<Fact>]
    let ``PropertiesChanged sobre path desconocido se ignora`` () =
        let result = Raw.applyChange (changeMounts nowhere [ "/x" ]) baseObjects
        test <@ result = baseObjects @>

    [<Fact>]
    let ``PropertiesChanged sobre interfaz desconocida se ignora`` () =
        let change = PropertiesChanged (sda1, "org.freedesktop.UDisks2.Loop", props [ "Autoclear", RBool true ], [])
        test <@ Raw.applyChange change baseObjects = baseObjects @>

    [<Fact>]
    let ``invalidated borra la propiedad del mapa`` () =
        let change = PropertiesChanged (sda1, blockIface, Map.empty, [ "IdLabel" ])
        let blockProps = Raw.applyChange change baseObjects |> Map.find sda1 |> Map.find blockIface
        test <@ not (Map.containsKey "IdLabel" blockProps) @>
        test <@ Map.containsKey "IdType" blockProps @>

    [<Fact>]
    let ``si una propiedad esta en changed e invalidated gana invalidated`` () =
        let change = PropertiesChanged (sda1, blockIface, props [ "IdLabel", RString "X" ], [ "IdLabel" ])
        let blockProps = Raw.applyChange change baseObjects |> Map.find sda1 |> Map.find blockIface
        test <@ not (Map.containsKey "IdLabel" blockProps) @>

    [<Fact>]
    let ``applyAll aplica en orden cronologico`` () =
        let result = Raw.applyAll [ changeMounts sda1 [ "/a" ]; changeMounts sda1 [ "/b" ] ] baseObjects
        let value = result |> Map.find sda1 |> Map.find fsIface |> Map.find "MountPoints"
        test <@ value = mountPoints [ "/b" ] @>

    // Convergencia: el snapshot de GetManagedObjects puede incluir ya un prefijo del buffer.
    // Reproducir el buffer completo sobre ese snapshot debe dar lo mismo que sobre el estado base.
    [<Fact>]
    let ``reproducir el buffer sobre un snapshot que ya contiene un prefijo converge`` () =
        let buffer =
            [ changeMounts sda1 [ "/run/media/dsanroma/PTW_1" ]
              PropertiesChanged (sda1, blockIface, props [ "IdLabel", RString "X" ], [])
              changeMounts sda1 []
              InterfacesRemoved (sda1, [ blockIface; fsIface; partIface ])
              InterfacesAdded (sda2, Map.ofList [ blockIface, props [ "IdLabel", RString "B" ]
                                                  fsIface, props [ "MountPoints", mountPoints [] ] ])
              changeMounts sda2 [ "/run/media/dsanroma/B" ]
              PropertiesChanged (sda2, blockIface, Map.empty, [ "IdLabel" ]) ]

        let expected = Raw.applyAll buffer baseObjects

        for k in 0 .. List.length buffer do
            let snapshot = Raw.applyAll (List.take k buffer) baseObjects
            let replayed = Raw.applyAll buffer snapshot
            test <@ replayed = expected @>

    //----------------------------------------------------------------------------------------

    // Secuencia real capturada con gdbus monitor (Block.Format vfat sobre sda con tabla dos y sda1).
    [<Fact>]
    let ``secuencia real de Format vfat sobre disco entero`` () =
        let sda = "/org/freedesktop/UDisks2/block_devices/sda"
        let tableIface = "org.freedesktop.UDisks2.PartitionTable"
        let emptyIds = props [ "IdUsage", RString ""; "IdType", RString ""; "IdVersion", RString ""; "IdLabel", RString "" ]
        let vfatIds =
            props [ "IdUsage", RString "filesystem"; "IdType", RString "vfat"
                    "IdVersion", RString "FAT32"; "IdLabel", RString "TESTVFAT" ]

        let start : RawObjects =
            Map.ofList [ sda, Map.ofList [ blockIface, emptyIds; tableIface, props [ "Type", RString "dos" ] ]
                         sda1, partitionObject ]

        let beforeFilesystem =
            [ InterfacesRemoved (sda1, [ fsIface; partIface; blockIface ])
              InterfacesRemoved (sda, [ tableIface ])
              PropertiesChanged (sda, blockIface, vfatIds, []) ]

        let afterBlock = Raw.applyAll beforeFilesystem start
        // Estado intermedio real: Block ya dice vfat pero Filesystem todavia no existe.
        test <@ not (Map.containsKey sda1 afterBlock) @>
        test <@ not (Map.containsKey fsIface (Map.find sda afterBlock)) @>
        test <@ (Map.find sda afterBlock |> Map.find blockIface |> Map.find "IdType") = RString "vfat" @>

        let tail =
            [ InterfacesAdded (sda, Map.ofList [ fsIface, props [ "MountPoints", RArray []; "Size", RUInt64 0UL ] ])
              PropertiesChanged (sda, fsIface, Map.empty, [ "Size" ])
              changeMounts sda [ "/run/media/dsanroma/TESTVFAT" ] ]

        let final = Raw.applyAll tail afterBlock
        let fsProps = final |> Map.find sda |> Map.find fsIface
        test <@ fsProps = props [ "MountPoints", mountPoints [ "/run/media/dsanroma/TESTVFAT" ] ] @>

        // Convergencia sobre la secuencia real: cualquier prefijo ya aplicado da el mismo resultado.
        let buffer = beforeFilesystem @ tail
        for k in 0 .. List.length buffer do
            let snapshot = Raw.applyAll (List.take k buffer) start
            test <@ Raw.applyAll buffer snapshot = final @>
