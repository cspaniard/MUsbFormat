# MUsbFormat

Aplicación de escritorio para **formatear pen drives de forma segura**, escrita en F# con [Avalonia FuncUI](https://github.com/fsprojects/Avalonia.FuncUI).

![Captura de pantalla](docs/screenshot_01.png)

## Características

- Detecta unidades USB/MMC y las actualiza en vivo al enchufarlas o retirarlas.
- Sistemas de ficheros: **FAT32, exFAT, NTFS y ext4** (solo los que el sistema soporte realmente).
- Esquema de disco: **tabla de particiones (GPT o MBR)** o **sistema de ficheros directo** en el dispositivo (superfloppy).
- Modo de borrado: **rápido** o **relleno con ceros**.
- Validación de la etiqueta del volumen según las reglas de cada sistema de ficheros (longitud, caracteres prohibidos, ASCII, mayúsculas).
- Confirmación explícita antes de escribir, progreso del trabajo y cancelación.
- La ventana no se puede cerrar mientras se está escribiendo en el disco.

## Seguridad

Formatear destruye datos, así que el diseño intenta que formatear el disco equivocado sea difícil por construcción:

- **Sólo pen drives.** Se exige bus USB, dispositivo extraíble, sin rotación y tipo de medio `thumb` o vacío.
- **Rechazo de discos peligrosos.** Se descartan discos marcados como de sistema, de solo lectura, sin medio, o con puntos de montaje protegidos (`/`, `/boot`, `/efi`, `/home`, `/usr`, `/var`, `/etc`, `/opt`, `/srv`, `/root`). Se muestran todos los motivos a la vez, no solo el primero.
- **Revalidación antes de ejecutar.** Entre la confirmación y el primer paso se comprueba que el disco sigue presente, que es el mismo (identidad) y que su contenido no ha cambiado.
- **Tipos que impiden saltarse las comprobaciones.** Un disco solo puede formatearse si pasó por `Eligibility.check`, y una petición solo existe si pasó por `FormatRequest.create`.

> La heurística `isPenDrive` aún no está verificada contra todos los tipos de dispositivo externo. Úsala con precaución y prueba primero con un pen drive sin datos importantes.

## Requisitos

- Linux con **UDisks2** disponible por D-Bus.
- **.NET SDK** (Se ha usado dotnet 10).
- Con polkit por defecto en CachyOS he podido formatear sin ser root.

## Compilar y ejecutar

```bash
git clone https://github.com/cspaniard/MUsbFormat.git
cd MUsbFormat
dotnet build
dotnet run --project MUsbFormat.App
```

## Arquitectura

La aplicación sigue el patrón **Model–View–Update (Elmish)**. La lógica de negocio es pura y los efectos secundarios (D-Bus, UDisks) quedan aislados en la capa de infraestructura.

| Proyecto | Responsabilidad |
|---|---|
| `MUsbFormat.Domain` | Modelo del dominio: discos, elegibilidad, etiquetas, petición de formateo, plan de pasos y errores. Sin dependencias de UI ni de sistema. |
| `MUsbFormat.Core` | Estado de la aplicación (`Model`), mensajes (`Msg`), efectos (`Effect`) y la función `update`. |
| `MUsbFormat.Infrastructure` | Integración con UDisks2/D-Bus, ejecución de pasos, lectura de instantáneas. |
| `MUsbFormat.UI` | Vistas y componentes de Avalonia FuncUI. |
| `MUsbFormat.App` | Punto de entrada y composición. |

### Flujo de un formateo

```
Disk ──Eligibility.check──▶ FormattableDisk
                                 │
opciones del usuario ────────────┴─FormatRequest.create──▶ FormatRequest
                                                                │
                                                       Planner.plan
                                                                ▼
                                          Plan ──Plan.revalidate──▶ ejecución paso a paso
```

Un `Plan` es una lista no vacía de pasos: desmontar lo que esté montado y después `FormatWhole`, o `CreateTable` + `CreatePartitionAndFormat`.

### Máquina de estados

```
Idle ─RequestConfirm─▶ Confirming ─ConfirmStart─▶ Running ─┬▶ Finished
  ▲                        │CancelConfirm                    └▶ Failed
  └────────Dismiss─────────┴───────────────────────────────────┘
```

## Estructura del repositorio en `./src`

```
MUsbFormat.Domain/
MUsbFormat.Core/
MUsbFormat.Infrastructure/
MUsbFormat.UI/
MUsbFormat.App/
```

## Tests

`dotnet test`

## Licencia

MIT - ver `LICENSE`
