module Day2

open Util

type RobotState = {
    TotalDistance: int
    CurrentChar: char
}

let waypoints = Map [ ('r', 0); ('o', 1); ('y', 2); ('g', 3); ('b', 4); ('v', 5) ]

let distanceBetweenLetters (a: char) (b: char): int = (waypoints[b] - waypoints[a] + 5) % 6 + 1

let runStep (state: RobotState) nextStep: RobotState = {
    TotalDistance = state.TotalDistance + distanceBetweenLetters state.CurrentChar nextStep
    CurrentChar = nextStep
}

let runPart (input: string) = (Seq.fold runStep { TotalDistance = 0; CurrentChar = 'r' } input).TotalDistance

let countOccurrencesOfCharInString (c: char) (str: string) = str |> Seq.filter ((=) c) |> Seq.length

let rearrangeForMaximumDistance (input: string): string =
    Map.keys waypoints
    |> Seq.sortByDescending (distanceBetweenLetters 'r')
    |> Seq.map (fun x -> String.replicate (countOccurrencesOfCharInString x input) (string x))
    |> String.concat ""

let part1 (input: string) = input |> getTrimmedString |> runPart
let part2 (input: string) = input |> getTrimmedString |> rearrangeForMaximumDistance |> runPart

let part1TestExpected = 16
let part2TestExpected = 32
