namespace MUsbFormat.Core

open MUsbFormat.Domain

type ReadError =
    | Unavailable of message: string

/// Frontera con UDisks2. Ninguna operacion lanza: todo fallo viaja en el Result.
type IUDisksClient =
    abstract GetManagedObjects: unit -> Async<Result<RawObjects, ReadError>>
    abstract Execute: Step -> Async<Result<unit, StepError>>
    abstract CancelJob: jobPath: string -> Async<Result<unit, StepError>>
