namespace MUsbFormat.UI

open Avalonia.Controls
open Avalonia.Media
open Avalonia.Layout
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types

type Choice<'a> = {
    ChoiceText: string
    ChoiceEnabled: bool
    ChoiceValue: 'a
}

type StepState =
    | StepDone
    | StepCurrent
    | StepPending

module Components =

    let private errorColor = "#D13438"
    let private mutedColor = "#8A8A8A"

    let heading (text: string) : IView =
        TextBlock.create [
            TextBlock.text text
            TextBlock.fontSize 20.0
            TextBlock.fontWeight FontWeight.Bold
            TextBlock.textWrapping TextWrapping.Wrap
        ]

    let caption (text: string) : IView =
        TextBlock.create [
            TextBlock.text text
            TextBlock.fontWeight FontWeight.SemiBold
        ]

    let body (text: string) : IView =
        TextBlock.create [
            TextBlock.text text
            TextBlock.textWrapping TextWrapping.Wrap
        ]

    let note (text: string) : IView =
        TextBlock.create [
            TextBlock.text text
            TextBlock.foreground mutedColor
            TextBlock.textWrapping TextWrapping.Wrap
        ]

    let errorText (text: string) : IView =
        TextBlock.create [
            TextBlock.text text
            TextBlock.foreground errorColor
            TextBlock.textWrapping TextWrapping.Wrap
        ]

    // Texto largo y copiable, para el detalle tecnico.
    let detailBox (text: string) : IView =
        TextBox.create [
            TextBox.text text
            TextBox.isReadOnly true
            TextBox.textWrapping TextWrapping.Wrap
        ]

    let field (title: string) (control: IView) : IView =
        StackPanel.create [
            StackPanel.spacing 4.0
            StackPanel.children [ caption title; control ]
        ]

    let card (children: IView list) : IView =
        Border.create [
            Border.borderThickness 1.0
            Border.borderBrush "#55808080"
            Border.cornerRadius 6.0
            Border.padding 12.0
            Border.child (StackPanel.create [ StackPanel.spacing 6.0; StackPanel.children children ])
        ]

    let button (text: string) (enabled: bool) (onClick: unit -> unit) : IView =
        Button.create [
            Button.content text
            Button.isEnabled enabled
            Button.onClick (fun _ -> onClick ())
        ]

    let dangerButton (text: string) (onClick: unit -> unit) : IView =
        Button.create [
            Button.content text
            Button.background "#C42B1C"
            Button.foreground "white"
            Button.onClick (fun _ -> onClick ())
        ]

    let buttonRow (buttons: IView list) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.horizontalAlignment HorizontalAlignment.Right
            StackPanel.spacing 8.0
            StackPanel.children buttons
        ]

    let progressBar (fraction: float option) : IView =
        match fraction with
        | Some value ->
            ProgressBar.create [
                ProgressBar.isIndeterminate false
                ProgressBar.minimum 0.0
                ProgressBar.maximum 1.0
                ProgressBar.value value
            ]
        | None -> ProgressBar.create [ ProgressBar.isIndeterminate true ]

    let stepRow (state: StepState) (text: string) : IView =
        let mark, weight =
            match state with
            | StepDone -> "✔", FontWeight.Normal
            | StepCurrent -> "▶", FontWeight.SemiBold
            | StepPending -> "○", FontWeight.Normal

        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.spacing 8.0
            StackPanel.children [
                TextBlock.create [ TextBlock.text mark; TextBlock.fontWeight weight ]
                TextBlock.create [ TextBlock.text text; TextBlock.fontWeight weight ]
            ]
        ]

    let choice (text: string) (enabled: bool) (value: 'a) : Choice<'a> =

        {
            ChoiceText = text
            ChoiceEnabled = enabled
            ChoiceValue = value
        } : Choice<'a>

    // Cada item lleva su valor en Tag: la eleccion no se resuelve por posicion, y un evento
    // sin item (el control se vacia al cambiar la lista) se ignora: deseleccionar no es una accion del usuario.
    let choiceBox<'a when 'a: equality> (placeholder: string) (enabled: bool) (choices: Choice<'a> list)
                                        (selected: 'a option) (onPick: 'a -> unit)
        : IView =

        let index =
            selected
            |> Option.bind (fun value -> choices |> List.tryFindIndex (fun c -> c.ChoiceValue = value))
            |> Option.defaultValue -1

        // Clave derivada de las opciones: si cambia la lista, se recrea el control
        let key =
            choices
            |> List.map (fun c -> $"{c.ChoiceText}|{c.ChoiceEnabled}")
            |> String.concat "\n"

        let onItem (item: obj) : unit =
            match item with
            | :? ComboBoxItem as container ->
                match container.Tag with
                | :? 'a as value -> onPick value
                | _ -> ()
            | _ -> ()

        (ComboBox.create [
            ComboBox.placeholderText placeholder
            ComboBox.isEnabled enabled
            ComboBox.horizontalAlignment HorizontalAlignment.Stretch
            ComboBox.viewItems [
                for c in choices do
                    ComboBoxItem.create [
                        ComboBoxItem.content c.ChoiceText
                        ComboBoxItem.isEnabled c.ChoiceEnabled
                        ComboBoxItem.tag (box c.ChoiceValue)
                    ]
            ]
            ComboBox.selectedIndex index
            ComboBox.onSelectedItemChanged onItem
        ]
        |> View.withKey key) :> IView
