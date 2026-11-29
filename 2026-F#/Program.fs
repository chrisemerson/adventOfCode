open System
open System.IO
open System.Diagnostics
open System.Reflection

type Options = {
    Day: int
    Part: int option
    UseSample: bool
}

type DayPart = {
    Solve: string -> string
    Expected: string option
}

let green text = sprintf "\u001b[32m%s\u001b[0m" text
let red text = sprintf "\u001b[31m%s\u001b[0m" text

let findDay (dayNum: int) : Result<DayPart * DayPart, string> =
    let assembly = Assembly.GetExecutingAssembly()
    let moduleName = sprintf "Day%d" dayNum

    let dayType =
        assembly.GetTypes()
        |> Array.tryFind (fun t -> t.Name = moduleName)

    match dayType with
        | None ->
            Error (sprintf "Module '%s' not found. Mare sure %s/%s.fs exists and declares 'module %s'." moduleName moduleName moduleName moduleName)

        | Some t ->
            let flags = BindingFlags.Public ||| BindingFlags.Static
            let getPartFn funcName =
                match t.GetMethod(funcName, flags) with
                    | null -> None
                    | m ->
                        Some (fun (input: string) ->
                            let res = m.Invoke(null, [| box input |])
                            string res
                        )

            let getExpectedVal propName =
                match t.GetProperty(propName, flags) with
                    | null -> None
                    | p ->
                        match p.GetValue(null) with
                        | null -> None
                        | v -> Some (string v)

            match getPartFn "part1", getPartFn "part2" with
                | Some p1, Some p2 ->
                    let part1 = { Solve = p1; Expected = getExpectedVal "part1TestExpected" }
                    let part2 = { Solve = p2; Expected = getExpectedVal "part2TestExpected" }
                    Ok (part1, part2)
                | _ -> Error (sprintf "Module '%s' must define public 'part1' and 'part2' functions." moduleName)

let parseArgs (argv: string array) : Result<Options, string> =
    let flags, positional = argv |> Array.partition (fun s -> s.StartsWith("-"))
    let useSample = flags |> Array.exists (fun f -> f = "--test" || f = "-t")

    match positional with
        | [| d |] ->
            match Int32.TryParse d with
                | true, day -> Ok { Day = day; Part = None; UseSample = useSample }
                | false, _ -> Error (sprintf "Invalid day number: '%s'" d)

        | [| d; p |] ->
            match Int32.TryParse d, Int32.TryParse p with
                | (true, day), (true, 1) -> Ok { Day = day; Part = Some 1; UseSample = useSample }
                | (true, day), (true, 2) -> Ok { Day = day; Part = Some 2; UseSample = useSample }
                | (true, day), (true, _) -> Error "Part must be 1 or 2"
                | _ -> Error "Day and part must be integers"

        | _ -> Error "Usage: dotnet run <day> [part] [--test | -t]"

let runPart label (part: DayPart) isTest input =
    let sw = Stopwatch.StartNew()
    let result = part.Solve input
    sw.Stop()

    let status =
        if not isTest then
            ""
        else
            match part.Expected with
                | None -> " (no expected value defined)"
                | Some expected when result = expected -> sprintf " -> %s" (green "Test OK")
                | Some expected -> sprintf " -> %s (expected %s)" (red "Test failed") expected

    printfn "%s: %s (%.2f ms)%s" label result sw.Elapsed.TotalMilliseconds status

[<EntryPoint>]
let main argv =
    match parseArgs argv with
        | Error msg ->
            eprintfn "%s" msg
            1

        | Ok opts ->
            match findDay opts.Day with
                | Error msg ->
                    eprintfn "%s" msg
                    1

                | Ok (p1, p2) ->
                    let fileName = if opts.UseSample then "sample.txt" else "input.txt"
                    let inputPath = Path.Combine(AppContext.BaseDirectory, sprintf "Day%d/%s" opts.Day fileName)

                    if not (File.Exists inputPath) then
                        eprintfn "Could not find %s for Day %d." fileName opts.Day
                        1
                    else
                        let input = File.ReadAllText(inputPath).TrimEnd()
                        printfn "=== Day %d (%s) ===" opts.Day fileName

                        match opts.Part with
                            | Some 1 -> runPart "Part 1" p1 opts.UseSample input
                            | Some 2 -> runPart "Part 2" p2 opts.UseSample input
                            | None ->
                                runPart "Part 1" p1 opts.UseSample input
                                runPart "Part 2" p2 opts.UseSample input
                            | _ -> ()
                        0
