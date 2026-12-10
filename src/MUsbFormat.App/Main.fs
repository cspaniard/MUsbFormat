module MUsbFormat.App.Main

open Avalonia

[<EntryPoint>]
let main (argv: string[]) : int =
    AppBuilder
        .Configure<App>()
        .UsePlatformDetect()
        .StartWithClassicDesktopLifetime(argv)
