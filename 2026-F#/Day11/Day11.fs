module Day11

open Util

type InstructionType = Addition | Subtraction
type InstructionConditionComparator = GreaterThan | LessThan
type InstructionCondition = { Comparator: InstructionConditionComparator; Comparison: int64 }
type Instruction = { Type: InstructionType; Operand: int64; Condition: InstructionCondition option }

let parseInstruction (instructionString: string) (cond: InstructionCondition option) =
    match instructionString with
    | t when t.Contains " + " ->
        let parts = t.Split " + "
        { Type = Addition; Operand = (int64 parts[1]); Condition = cond }
    | t when t.Contains " - " ->
        let parts = t.Split " - "
        { Type = Subtraction; Operand = (int64 parts[0].[6..]); Condition = cond }
    | _ -> failwith "Failed to parse instruction"

let parseCondition (conditionString: string) =
    match conditionString with
    | t when t.StartsWith "< " -> Some { Comparator = LessThan; Comparison = (int64 t[2..]) }
    | t when t.StartsWith "> " -> Some { Comparator = GreaterThan; Comparison = (int64 t[2..]) }
    | t -> failwithf $"Something went wrong parsing the condition '%A{t}'"

let parseLine (line: string) =
    match line with
    | t when t.Contains "if acc" ->
        let parts = t.Split(" if acc ")
        parseInstruction parts[0] (parseCondition parts[1])
    | t -> parseInstruction t None

let parseInput input =
    getTrimmedLines input
    |> Array.map parseLine

let runInstruction (acc: int64) (instr: Instruction) =
    let runInstruction =
        match instr.Condition with
        | Some c when c.Comparator = GreaterThan -> acc > c.Comparison
        | Some c when c.Comparator = LessThan -> acc < c.Comparison
        | _ -> true

    if not runInstruction then acc
    else
        match instr.Type with
        | Addition -> acc + instr.Operand
        | Subtraction -> instr.Operand - acc

let solve (seed: int64) (instructions: Instruction[]) = instructions |> Array.fold runInstruction seed
let part1 (input: string) = parseInput input |> solve 2026L |> string
let part2 (input: string) = parseInput input |> solve 0L

let part1TestExpected = "3545"
let part2TestExpected = 0
