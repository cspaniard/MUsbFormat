namespace MUsbFormat.Domain

type StepError =
    | NotAuthorized
    | AuthDismissed
    | DeviceBusy
    | DeviceGone
    | Cancelled
    | InvalidObjectPath of path: string
    | Failed of message: string

type FormatError =
    | NotEligible of Ineligible list
    | InvalidRequest of RequestError list
    | Stale of RevalidateError
    | StepFailed of step: Step * error: StepError
