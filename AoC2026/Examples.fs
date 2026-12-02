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