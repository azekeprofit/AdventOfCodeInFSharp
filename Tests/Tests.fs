module Tests

open System
open Xunit


[<Fact>]
let ``2025 day 01 part 1 example`` () =
    Assert.Equal(Day1Year2025.part1 Day1Year2025Inputs.example, 3)

[<Fact>]
let ``2025 day 01 part 1`` () =
    Assert.Equal(Day1Year2025.part1 Day1Year2025Inputs.data, 1031)

[<Fact>]
let ``2025 day 01 part 2 example`` () =
    Assert.Equal(Day1Year2025.part2 Day1Year2025Inputs.example, 6)

[<Fact>]
let ``2025 day 01 part 2 wraparound`` () =
    Assert.Equal(Day1Year2025.part2 Day1Year2025Inputs.wraparound, 10)

[<Fact>]
let ``2025 day 01 part 2`` () =
    Assert.Equal(Day1Year2025.part2 Day1Year2025Inputs.data, 5831)

[<Fact>]
let ``2025 day 02 part 1`` () =
    Assert.Equal(Day2Year2025.part1 Day2Year2025Inputs.data, 28844599675I)

[<Fact>]
let ``2025 day 02 part 2`` () =
    Assert.Equal(Day2Year2025.part2 Day2Year2025Inputs.data, 48778605167I)


[<Fact>]
let ``2025 day 03 part 1 example`` () =
    Assert.Equal(Day3Year2025.part1 Day3Year2025Inputs.example, 357)

[<Fact>]
let ``2025 day 03 part 1`` () =
    Assert.Equal(Day3Year2025.part1 Day3Year2025Inputs.data, 17535)

[<Fact>]
let ``2025 day 03 part 2 example`` () =
    Assert.Equal(Day3Year2025.part2 Day3Year2025Inputs.example, 3121910778619I)

[<Fact>]
let ``2025 day 03 part 2`` () =
    Assert.Equal(Day3Year2025.part2 Day3Year2025Inputs.data, 173577199527257I)

[<Fact(Skip="takes too long")>]
let ``2025 day 03 part 2 bad`` () =
    Assert.Equal(Day3Year2025.part2Dumb Day3Year2025Inputs.data, 173577199527257I)

[<Fact>]
let ``2025 day 04 part 1 example`` () =
    Assert.Equal(Day4Year2025.part1 Day4Year2025Inputs.example, 13)

[<Fact>]
let ``2025 day 04 part 1`` () =
    Assert.Equal(Day4Year2025.part1 Day4Year2025Inputs.data, 1344)

[<Fact>]
let ``2025 day 04 part 2 example`` () =
    Assert.Equal(Day4Year2025.part2 Day4Year2025Inputs.example, 43)

[<Fact>]
let ``2025 day 04 part 2`` () =
    Assert.Equal(Day4Year2025.part2 Day4Year2025Inputs.data, 8112)

[<Fact>]
let ``2025 day 05 part 1 example`` () =
    Assert.Equal(Day5Year2025.part1 Day5Year2025Inputs.example, 3)

[<Fact>]
let ``2025 day 05 part 1 edge cases`` () =
    Assert.Equal(Day5Year2025.part1 Day5Year2025Inputs.edgeCases, 1)

[<Fact>]
let ``2025 day 05 part 1`` () =
    Assert.Equal(Day5Year2025.part1 Day5Year2025Inputs.data, 511)

[<Fact>]
let ``2025 day 05 part 2 example`` () =
    Assert.Equal(Day5Year2025.part2 Day5Year2025Inputs.example, 14I)

[<Fact>]
let ``2025 day 05 part 2 edge cases`` () =
    Assert.Equal(Day5Year2025.part2 Day5Year2025Inputs.edgeCases, 101)

[<Fact>]
let ``2025 day 05 part 2`` () =
    Assert.Equal(Day5Year2025.part2 Day5Year2025Inputs.data, 350939902751909I)

[<Fact>]
let ``2025 day 06 part 1 example`` () =
    Assert.Equal(Day6Year2025.part1 Day6Year2025Inputs.example, 4277556I)

[<Fact>]
let ``2025 day 06 part 1`` () =
    Assert.Equal(Day6Year2025.part1 Day6Year2025Inputs.data, 5316572080628I)

[<Fact>]
let ``2025 day 06 part 2 example`` () =
    Assert.Equal(Day6Year2025.part2 Day6Year2025Inputs.example, 3263827I)

[<Fact>]
let ``2025 day 06 part 2`` () =
    Assert.Equal(Day6Year2025.part2 Day6Year2025Inputs.data, 11299263623062I)


[<Fact>]
let ``2025 day 07 part 1 input validation`` () =
    Assert.Throws<Exception>(fun()->Day7Year2025.part1 Day7Year2025Inputs.inputValidation:>obj)

[<Fact>]
let ``2025 day 07 part 1 example`` () =
    Assert.Equal(Day7Year2025.part1 Day7Year2025Inputs.example, 21)

[<Fact>]
let ``2025 day 07 part 1`` () =
    Assert.Equal(Day7Year2025.part1 Day7Year2025Inputs.data, 1678)

[<Fact>]
let ``2025 day 07 part 2 example`` () =
    Assert.Equal(Day7Year2025.part2 Day7Year2025Inputs.example, 40I)

[<Fact>]
let ``2025 day 07 part 2`` () =
    Assert.Equal(Day7Year2025.part2 Day7Year2025Inputs.data, 357525737893560I)

[<Fact>]
let ``2025 day 08 part 1 input validation`` () =
    Assert.Throws<Exception>(fun ()-> Day8Year2025.part1 Day8Year2025Inputs.inputValidation 1000:>obj)

[<Fact>]
let ``2025 day 08 part 1 example`` () =
    Assert.Equal(Day8Year2025.part1 Day8Year2025Inputs.example 10, 40)

[<Fact>]
let ``2025 day 08 part 1`` () =
    Assert.Equal(Day8Year2025.part1 Day8Year2025Inputs.data 1000, 244188)

[<Fact>]
let ``2025 day 08 part 2 example`` () =
    Assert.Equal(Day8Year2025.part2 Day8Year2025Inputs.example, 25272)

[<Fact>]
let ``2025 day 08 part 2`` () =
    Assert.Equal(Day8Year2025.part2 Day8Year2025Inputs.data, 8361881885L)


[<Fact>]
let ``2025 day 09 part 1 input validation`` () =
    Assert.Throws<Exception>(fun ()-> Day9Year2025.part1 Day9Year2025Inputs.inputValidation:>obj)


[<Fact>]
let ``2025 day 09 part 1 example`` () =
    Assert.Equal(Day9Year2025.part1 Day9Year2025Inputs.example, 50)


[<Fact>]
let ``2025 day 09 part 1`` () =
    Assert.Equal(Day9Year2025.part1 Day9Year2025Inputs.data, 4781377701L)

[<Fact>]
let ``2025 day 09 part 2 example`` () =
    Assert.Equal(Day9Year2025.part2 Day9Year2025Inputs.example, 24L)

[<Fact>]
let ``2025 day 09 part 2`` () =
    Assert.Equal(Day9Year2025.part2 Day9Year2025Inputs.data, 1470616992L)

[<Fact>]
let ``2025 day 10 input validation: wrong number`` () =
    Assert.Throws<Exception>(fun ()-> Day10Year2025.part1 Day10Year2025Inputs.inputValidation:>obj)

[<Fact>]
let ``2025 day 10 input validation: list number doesn't correspond`` () =
    Assert.Throws<Exception>(fun ()-> Day10Year2025.part1 Day10Year2025Inputs.inputValidation2:>obj)

[<Fact>]
let ``2025 day 10 input validation: empty list`` () =
    Assert.Throws<Exception>(fun ()-> Day10Year2025.part1 Day10Year2025Inputs.inputValidation3:>obj)

[<Fact>]
let ``2025 day 10 part 1 example`` () =
    Assert.Equal(Day10Year2025.part1 Day10Year2025Inputs.example, 7)

[<Fact>]
let ``2025 day 10 part 1`` () =
    Assert.Equal(Day10Year2025.part1 Day10Year2025Inputs.data, 415)


// [<Fact>]
// let ``2025 day 10 part 2 example`` () =
//     Assert.Equal(Day10Year2025.part2 Day10Year2025Inputs.example, 33)

[<Fact>]
let ``2026 day 1 part 1 example`` () =
    Assert.Equal(Day1Year2026.part1 Day1Year2026Inputs.example, 186276)

[<Fact>]
let ``2026 day 1 part 1 data`` () =
    Assert.Equal(Day1Year2026.part1 Day1Year2026Inputs.data, 329571312)

[<Fact>]
let ``2026 day 1 part 2 example`` () =
    Assert.Equal(Day1Year2026.part2 Day1Year2026Inputs.example, 193050)

[<Fact>]
let ``2026 day 1 part 2 data`` () =
    Assert.Equal(Day1Year2026.part2 Day1Year2026Inputs.data, 158870400)

[<Fact>]
let ``2026 day 2 part 1 example 1`` () =
    Assert.Equal(Day2Year2026.part1 Day2Year2026Inputs.example, 16)

[<Fact>]
let ``2026 day 2 part 1 example 2`` () =
    Assert.Equal(Day2Year2026.part1 Day2Year2026Inputs.example2, 11)

[<Fact>]
let ``2026 day 2 part 1 example 3`` () =
    Assert.Equal(Day2Year2026.part1 Day2Year2026Inputs.example3, 30)

[<Fact>]
let ``2026 day 2 part 1 example 4`` () =
    Assert.Equal(Day2Year2026.part1 Day2Year2026Inputs.example4, 35)

[<Fact>]
let ``2026 day 2 part 1 data`` () =
    Assert.Equal(Day2Year2026.part1 Day2Year2026Inputs.data, 3559)

[<Fact>]
let ``2026 day 2 part 2 example 5`` () =
    Assert.Equal(Day2Year2026.part2 Day2Year2026Inputs.example5, 32)

[<Fact>]
let ``2026 day 2 part 2 example 6`` () =
    Assert.Equal(Day2Year2026.part2 Day2Year2026Inputs.example6, 33)

[<Fact>]
let ``2026 day 2 part 2 example 7`` () =
    Assert.Equal(Day2Year2026.part2 Day2Year2026Inputs.example7, 55)

[<Fact>]
let ``2026 day 2 part 2 example 8`` () =
    Assert.Equal(Day2Year2026.part2 Day2Year2026Inputs.example8, 103)

[<Fact>]
let ``2026 day 2 part 2 data`` () =
    Assert.Equal(Day2Year2026.part2 Day2Year2026Inputs.data, 5833)


[<Fact>]
let ``2026 day 3 part 1 example 1`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example, 1)

[<Fact>]
let ``2026 day 3 part 1 example 2`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example2, 1)

[<Fact>]
let ``2026 day 3 part 1 example 3`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example3, 1)

[<Fact>]
let ``2026 day 3 part 1 example 4`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example4, 1)

[<Fact>]
let ``2026 day 3 part 1 example 5`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example5, 2)

[<Fact>]
let ``2026 day 3 part 1 example 6`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example6, 2)

[<Fact>]
let ``2026 day 3 part 1 example 7`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example7, 2)

[<Fact>]
let ``2026 day 3 part 1 example 8`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example8, 2)

[<Fact>]
let ``2026 day 3 part 1 example 9`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example9, 5)

[<Fact>]
let ``2026 day 3 part 1 example 10`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.example10, 30)

[<Fact>]
let ``2026 day 3 part 1 data`` () =
    Assert.Equal(Day3Year2026.part1 Day3Year2026Inputs.data, 288)

[<Fact>]
let ``2026 day 3 part 2 example 11`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.example11, 1)


[<Fact>]
let ``2026 day 3 part 2 example 12`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.example12, 1)


[<Fact>]
let ``2026 day 3 part 2 example 13`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.example13, 1)


[<Fact>]
let ``2026 day 3 part 2 example 14`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.example14, 1)


[<Fact>]
let ``2026 day 3 part 2 example contains 6, 1`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.exampleContains61, 6)


[<Fact>]
let ``2026 day 3 part 2 example contains 6, 2`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.exampleContains62, 6)


[<Fact>]
let ``2026 day 3 part 2 example contains 5`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.exampleContains5, 5)


[<Fact>]
let ``2026 day 3 part 2 example contains 196`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.exampleContains196, 196)

[<Fact>]
let ``2026 day 3 part 2 data`` () =
    Assert.Equal(Day3Year2026.part2 Day3Year2026Inputs.data, 1164)

[<Fact>]
let ``2026 day 4 part 1 example`` () =
    Assert.Equal(Day4Year2026.part1 Day4Year2026Inputs.example, 16)
[<Fact>]
let ``2026 day 4 part 1 data`` () =
    Assert.Equal(Day4Year2026.part1 Day4Year2026Inputs.data, 7843)

[<Fact>]
let ``2026 day 4 part 2 example`` () =
    Assert.Equal(Day4Year2026.part2 Day4Year2026Inputs.example2, 16)

[<Fact>]
let ``2026 day 4 part 2 data`` () =
    Assert.Equal(Day4Year2026.part2 Day4Year2026Inputs.data, 1581)

[<Fact>]
let ``2026 day 5 part 1 example`` () =
    Assert.Equal(Day5Year2026.part1 Day5Year2026Inputs.example, 4268UL)

[<Fact>]
let ``2026 day 5 part 1 data`` () =
    Assert.Equal(Day5Year2026.part1 Day5Year2026Inputs.data, 23691UL)

[<Fact>]
let ``2026 day 5 part 2 example`` () =
    Assert.Equal(Day5Year2026.part2 Day5Year2026Inputs.example, 35332647UL)

[<Fact>]
let ``2026 day 5 part 2 data`` () =
    Assert.Equal(Day5Year2026.part2 Day5Year2026Inputs.data, 41317490UL)

[<Fact>]
let ``2026 day 6 part 1 example`` () =
    Assert.Equal(Day6Year2026.part1 Day6Year2026Inputs.example, 6)

[<Fact>]
let ``2026 day 6 part 1 data`` () =
    Assert.Equal(Day6Year2026.part1 Day6Year2026Inputs.data, 1360)

[<Fact>]
let ``2026 day 6 part 2 example`` () =
    Assert.Equal(Day6Year2026.part2 Day6Year2026Inputs.example Day6Year2026Inputs.pointsPosExample 7, (12,22))

[<Fact>]
let ``2026 day 6 part 2 data`` () =
    Assert.Equal(Day6Year2026.part2 Day6Year2026Inputs.data Day6Year2026Inputs.pointsPos 2026, (46,37))

[<Fact>]
let ``2026 day 7 part 1 example`` () =
    Assert.Equal(Day7Year2026.part1 Day7Year2026Inputs.example, (10185,13797))

[<Fact>]
let ``2026 day 7 part 1 data`` () =
    Assert.Equal(Day7Year2026.part1 Day7Year2026Inputs.data, (10044,11358))
