module MUsbFormat.Infrastructure.Tests.ErrorMapTests

open System
open Xunit
open Swensen.Unquote
open Tmds.DBus.Protocol
open MUsbFormat.Domain
open MUsbFormat.Infrastructure

let private udisks (name: string) = "org.freedesktop.UDisks2.Error." + name

[<Fact>]
let ``error real: Failed con el dispositivo ocupado es DeviceBusy`` () =
    let message = "Error wiping device: Failed to open the device '/dev/sda': Device or resource busy"
    test <@ ErrorMap.ofReply (udisks "Failed") message = DeviceBusy @>

[<Fact>]
let ``Failed sin busy conserva nombre y mensaje`` () =
    test <@ ErrorMap.ofReply (udisks "Failed") "boom" = StepError.Failed (udisks "Failed" + ": boom") @>

[<Fact>]
let ``autorizacion`` () =
    test <@ ErrorMap.ofReply (udisks "NotAuthorized") "" = NotAuthorized @>
    test <@ ErrorMap.ofReply (udisks "NotAuthorizedCanObtain") "" = NotAuthorized @>
    test <@ ErrorMap.ofReply "org.freedesktop.PolicyKit.Error.NotAuthorized" "" = NotAuthorized @>
    test <@ ErrorMap.ofReply (udisks "NotAuthorizedDismissed") "" = AuthDismissed @>

[<Fact>]
let ``DeviceBusy por nombre y dispositivo desaparecido`` () =
    test <@ ErrorMap.ofReply (udisks "DeviceBusy") "" = DeviceBusy @>
    test <@ ErrorMap.ofReply "org.freedesktop.DBus.Error.UnknownObject" "" = DeviceGone @>
    test <@ ErrorMap.ofReply "org.freedesktop.DBus.Error.UnknownMethod" "" = DeviceGone @>

[<Fact>]
let ``una respuesta de error D-Bus se mapea desde la excepcion`` () =
    // SIN CONFIRMAR: el orden de parametros (nombre, mensaje) del constructor.
    let ex = DBusErrorReplyException(udisks "DeviceBusy", "ocupado")
    test <@ ErrorMap.ofException ex = DeviceBusy @>
    test <@ ErrorMap.errorNameOption ex = Some (udisks "DeviceBusy") @>

[<Fact>]
let ``una excepcion dentro de AggregateException se desenvuelve`` () =
    let ex = AggregateException(DBusErrorReplyException(udisks "NotMounted", ""))
    test <@ ErrorMap.errorNameOption ex = Some (udisks "NotMounted") @>

[<Fact>]
let ``una excepcion cualquiera es Failed con su mensaje`` () =
    test <@ ErrorMap.ofException (InvalidOperationException "x") = StepError.Failed "x" @>
    test <@ ErrorMap.errorNameOption (InvalidOperationException "x") = None @>

[<Fact>]
let ``Cancelled se mapea con el nombre real de UDisks`` () =
    test <@ ErrorMap.ofReply "org.freedesktop.UDisks2.Error.Cancelled" "Error erasing device: Job was canceled" = StepError.Cancelled @>
