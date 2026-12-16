namespace MUsbFormat.Domain

type Step =
    | Unmount of block: BlockId
    | CreateTable of disk: BlockId * table: TableType * erase: EraseMode
    | CreatePartitionAndFormat of disk: BlockId * table: TableType * fs: FsKind * label: Label
    | FormatWhole of disk: BlockId * fs: FsKind * label: Label * erase: EraseMode

type RevalidateError =
    | DiskGone
    | IdentityChanged
    | ContentsChanged
    | NoLongerEligible of Ineligible list

[<AutoOpen>]
module PlanTypes =

    /// Siempre tiene al menos un paso: First más Rest.
    type Plan =
        private {
            Request: FormatRequest
            FirstStep: Step
            RemainingSteps: Step list
        }

    module Planner =

        let private unmounts (disk: Disk) : Step list =
            let mounted (fsInfoOption: FsInfo option) =
                fsInfoOption
                |> Option.exists (fun fsInfo -> not (List.isEmpty fsInfo.MountPoints))

            match disk.Contents with
            | Blank -> []
            | Superfloppy fs -> if mounted (Some fs) then [ Unmount disk.Block ] else []
            | Partitioned partitionList ->
                partitionList
                |> List.filter (fun p -> mounted p.FsInfo)
                |> List.map (fun p -> Unmount p.Id)

        let plan (req: FormatRequest) : Plan =
            let disk = FormatRequest.getTarget req |> FormattableDisk.disk
            let fsKind = FormatRequest.getFileSystem req
            let label = FormatRequest.getLabel req
            let eraseMode = FormatRequest.getEraseMode req

            let head, tail =
                match FormatRequest.getLayout req with
                | SingleFilesystem -> FormatWhole (disk.Block, fsKind, label, eraseMode), []
                | PartitionTable t ->
                    CreateTable(disk.Block, t, eraseMode), [ CreatePartitionAndFormat(disk.Block, t, fsKind, label) ]

            match unmounts disk with
            | [] -> { Request = req; FirstStep = head; RemainingSteps = tail }
            | u :: us -> { Request = req; FirstStep = u; RemainingSteps = us @ (head :: tail) }

    module Plan =

        let request (plan: Plan) : FormatRequest = plan.Request
        let target (plan: Plan) : Disk = FormatRequest.getTarget plan.Request |> FormattableDisk.disk
        let start (plan: Plan) : Step * Step list = plan.FirstStep, plan.RemainingSteps
        let steps (plan: Plan) : Step list = plan.FirstStep :: plan.RemainingSteps

        /// Comprueba contra el estado actual antes de ejecutar el primer paso.
        let revalidate (diskList: Disk list) (plan: Plan) : Result<Plan, RevalidateError> =
            let expected = target plan

            match diskList |> List.tryFind (fun d -> d.Block = expected.Block) with
            | None -> Error DiskGone
            | Some foundDisk when foundDisk.Identity <> expected.Identity -> Error IdentityChanged
            | Some foundDisk when foundDisk.Contents <> expected.Contents -> Error ContentsChanged
            | Some foundDisk ->
                match Eligibility.check foundDisk with
                | Ok _ -> Ok plan
                | Error errors -> Error (NoLongerEligible errors)
