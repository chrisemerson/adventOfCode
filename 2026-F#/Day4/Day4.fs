module Day4

open Util

let everyNth str n = str |> Seq.chunkBySize n |> Seq.transpose
let allSame sequence = sequence |> Seq.filter (fun x -> x <> '?') |> Seq.distinct |> Seq.length <= 1
let testSequenceWithLength s length = everyNth s length |> Seq.forall allSame
let testSequence s = [ 1 .. Seq.length s ] |> Seq.find (testSequenceWithLength s)

let part1 (input: string) = input |> getTrimmedLines |> Seq.map testSequence |> Seq.sum
let part2 (input: string) = input |> getTrimmedLines |> String.concat "" |> testSequence

let part1TestExpected = 31
let part2TestExpected = 16
