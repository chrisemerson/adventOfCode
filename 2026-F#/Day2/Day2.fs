module Day2

open Util

let waypoints = "roygbv"

let distBetweenLetters (a: char) (b: char) = (waypoints.IndexOf(b) - waypoints.IndexOf(a) + 5) % 6 + 1

let runStep (total, curr) next = total + distBetweenLetters curr next, next
let runPart (input: string) = Seq.fold runStep (0, 'r') input |> fst

let rearrangeForMaximumDistance input = input |> Seq.sortByDescending (distBetweenLetters 'r') |> System.String.Concat

let part1 (input: string) = input |> getTrimmedString |> runPart
let part2 (input: string) = input |> getTrimmedString |> rearrangeForMaximumDistance |> runPart

let part1TestExpected = 16
let part2TestExpected = 32
