namespace AoC2026

open AoC.TestRunner

module Examples =

    // Day1
    let input1() = getInput 1

    let examples1_1 = [| "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76" |]

    let exampleResults1_1 = [| "186276" |]

    let examples1_2 = examples1_1

    let exampleResults1_2 = [| "193050" |]

    // Day2
    let input2() = getInput 2

    let examples2_1 = [| "obbvb"; "roygbv"; "vbgyor"; "vvvvvv" |]

    let exampleResults2_1 = [| "16"; "11"; "30"; "35" |]

    let examples2_2 = [| "rybryb"; "vrvbvg"; "groovyyoyo"; "roygbvroygbvroygbv" |]

    let exampleResults2_2 = [| "32"; "33"; "55"; "103" |]

    // Day3
    let input3() = getInput 3

    let examples3_1 = [| "#...#\n.....\n.....\n.....\n#...#"; ".#..#\n.....\n.....\n.#..#\n....."; ".....\n.....\n.##..\n.##..\n....."; "#.###\n.##.#\n##.##\n.#.#.\n.##.#"; "#..#\n.##.\n.##.\n#..#"; "#...#\n.....\n..#.#\n.....\n#.#.#"; "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#"; ".##..\n.##.#\n.....\n#.##.\n..##."; "#.#.#\n.....\n#.#.#\n.....\n#.#.#"; "#####\n#####\n#####\n#####\n#####" |]

    let exampleResults3_1 = [| "1"; "1"; "1"; "1"; "2"; "2"; "2"; "2"; "5"; "30" |]

    let examples3_2 = [| "#...#\n.....\n.....\n.....\n#...#"; ".#...\n....#\n.....\n#....\n...#."; "..#..\n.....\n#...#\n.....\n..#.."; "....#..\n.......\n#......\n.......\n......#\n.......\n..#...."; "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#"; "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#.."; "#.###\n.##.#\n##.##\n.#.#.\n.##.#"; "#######\n#######\n#######\n#######\n#######\n#######\n#######" |]

    let exampleResults3_2 = [| "1"; "1"; "1"; "1"; "6"; "6"; "5"; "196" |]

    // Day4
    let input4() = getInput 4

    let examples4_1 = [| "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???"; "r??o"; "?b??b?"; "???????"; "???yro"; "?o?y" |]

    let exampleResults4_1 = [| "16"; "2"; "1"; "1"; "3"; "3" |]

    let examples4_2 = [| "rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r" |]

    let exampleResults4_2 = [| "16" |]

    // Day5
    let input5() = getInput 5

    let examples5_1 = [| "[9] [*9] [/2] [1->9] [oct] [bksp]" |]

    let exampleResults5_1 = [| "4268" |]

    let examples5_2 = examples5_1

    let exampleResults5_2 = [| "35332647" |]

    // Day6
    let input6() = getInput 6

    let examples6_1 = [| "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3" |]

    let exampleResults6_1 = [| "6" |]

    let examples6_2 = examples6_1

    let exampleResults6_2 = [| "12,22" |]

    // Day7
    let input7() = getInput 7

    let examples7_1 = [| "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B" |]

    let exampleResults7_1 = [| "10185,13797" |]

    let examples7_2 = [||]

    let exampleResults7_2 = [||]

    // Day8
    let input8() = getInput 8

    let examples8_1 = [| "Seed: abcde\nPassword start: 60\nPassword length: 8" |]

    let exampleResults8_1 = [| "dceacbed" |]

    let examples8_2 = examples8_1

    let exampleResults8_2 = [| "edebcaac" |]

    // Day9
    let input9() = getInput 9

    let examples9_1 = [| "...#..\n......\nF...F.\nL..7..\n......\n...#.."; "F-7\n|#|\nL-J"; "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n.........." |]

    let exampleResults9_1 = [| "290521"; "50104"; "1853455" |]

    let examples9_2 = [|"...#..\n......\nF...F.\nL..7..\n......\n...#.."; "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n.........."|]

    let exampleResults9_2 = [| "662985"; "2663193" |]
