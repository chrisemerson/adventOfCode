module Day5

open System.Text.RegularExpressions

type Operation =
    | Append of int
    | Multiply of int
    | Divide of int
    | Replace of int * int
    | Octal
    | Backspace
    | Unknown of string

let parseToken token=
    match token with
    | "oct"                    -> Octal
    | "bksp"                   -> Backspace
    | t when t.StartsWith("*") -> Multiply (int t[1..])
    | t when t.StartsWith("/") -> Divide (int t[1..])
    | t when t.Contains("->")  ->
        let parts = t.Split("->")
        Replace (int parts[0], int parts[1])
    | t ->
        match System.Int32.TryParse(t) with
            | true, n -> Append n
            | _       -> Unknown t

let parseInput (input: string)=
    Regex.Matches(input, @"\[(.*?)\]")
    |> Seq.map (fun m -> m.Groups[1].Value |> parseToken)
    |> Seq.toList

let runOperation (current: string) (instruction: Operation) =
    match instruction with
    | Append n -> string (int $"{current}{n}")
    | Multiply n -> string ((int current) * n)
    | Divide n -> string ((int current) / n)
    | Replace (a, b) -> current.Replace(string a, string b)
    | Octal -> System.Convert.ToString(int current, 8)
    | Backspace -> if current.Length <= 1 then "0" else current[..current.Length - 2]
    | Unknown t -> failwith $"Unsupported operation: {t}"

let runOperationWithLimit (current: string) (instruction: Operation) =
    let result = runOperation current instruction
    if (int result) > 9999 then current else result

let normaliseList lst = List.map int lst |> List.distinct |> List.map string

let rec tryAllButtons states len instructions =
    match len with
    | 0 -> normaliseList states
    | n when n > 0 ->
        let newStates = List.collect (fun s -> List.map (runOperation s) instructions) states
        tryAllButtons (normaliseList (states @ newStates)) (len - 1) instructions
    | _ ->
        let newStates = normaliseList (List.collect (fun s -> List.map (runOperationWithLimit s) instructions) states)
        let unseenStates = normaliseList (List.filter (fun x -> not (List.contains x states)) newStates)
        if unseenStates.IsEmpty
            then states
            else tryAllButtons (states @ unseenStates) len instructions

let runPart input comboFn = parseInput input |> comboFn |> List.sumBy int
let part1 (input: string) = runPart input (tryAllButtons ["0"] 3)
let part2 (input: string) = runPart input (tryAllButtons ["0"] -1)

let part1TestExpected = 4268
let part2TestExpected = 35332647
