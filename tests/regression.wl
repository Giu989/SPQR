(* Run with WolframKernel -noprompt -script tests/regression.wl *)
Get[FileNameJoin[{DirectoryName[$InputFileName], "load.wl"}]];
Begin["SPQRRegression`"];

order = DegreeReverseLexicographic;
drl = "MonomialOrder" -> order;
silent = "PrintDebugInfo" -> 0;
keep = "DeleteGraph" -> False;
passed = 0;
failures = {};
check[name_, value_] := If[TrueQ[value], passed++, AppendTo[failures, name]; Print["FAIL ", name]];
zeroQ[expr_] := AllTrue[Flatten[{Together[expr]}], # === 0 &];

(* The Mathematica default is intentional. Check that omitting the option
   never causes the backend to silently choose its own ordering. *)
constructors = {
    {FindIrreducibleMonomials, {{x^2}, {x}}},
    {SortVariables, {{x^2}, {x}}},
    {BuildPolynomialSystem, {{x}, {x^2}, {x}}},
    {BuildCompanionMatrices, {{x^2}, {x}, {x, 1}}},
    {FindEliminationMonomials, {{x - y}, {x}, {y}}},
    {BuildEliminationSystems, {{x - y}, {x}, {y}}}
};
Do[
    {fn, args} = entry;
    check[{fn, "default"}, ("MonomialOrder" /. Options[fn]) === Lexicographic];
    check[{fn, "implicit order"}, Quiet[fn @@ args] === $Failed];
    Do[check[{fn, "unsupported", ord},
        Quiet[fn @@ Append[args, "MonomialOrder" -> ord]] === $Failed],
        {ord, {Lexicographic, DegreeLexicographic, {{1}}}}],
    {entry, constructors}
];
check["obsolete options", Quiet[BuildPolynomialSystem[{x}, {x^2}, {x}, drl,
    "IrreducibleMonomials" -> {x, 1}]] === $Failed];
check["obsolete trim", Quiet[BuildPolynomialSystem[{y}, {x - y}, {x, y}, drl,
    "EliminateVariables" -> {{x}, 0}]] === $Failed];
check["no graph created by failed preflight", FFAllAlgs[] === {}];

(* Independent characteristic-zero verification, including all coefficients
   of each monic GB polynomial in the same variable order. *)
reference[ideal_, vars_] := GroebnerBasis[ideal, vars, MonomialOrder -> order,
    CoefficientDomain -> RationalFunctions];
normalForm[p_, gb_, vars_] := Last[PolynomialReduce[p, gb, vars,
    MonomialOrder -> order, CoefficientDomain -> RationalFunctions]];
monic[gb_, vars_] := Module[{rules},
    rules[p_] := CoefficientRules[p, vars, order];
    SortBy[(#/First[Values[rules[#]]] &) /@ gb, First[Keys[rules[#]]] &]
];
compareBasis[ideal_, elim_, vars_] := Module[{system, result, ref},
    system = BuildEliminationSystems[ideal, elim, vars, drl];
    result = ReconstructEliminationSystems[system, silent];
    ref = If[elim === {}, ideal,
        GroebnerBasis[ideal, vars, elim, CoefficientDomain -> RationalFunctions]];
    ref = reference[ref, vars];
    check[{"GB", elim, vars}, ListQ[result] && Length[result] === Length[ref] &&
        zeroQ[monic[result, vars] - monic[ref, vars]]]
];
example = {x + y + z - 3 a, 3 x^2 z y - 5, x y z - 3 z + 3};
compareBasis[example, {z}, {x, y}];
compareBasis[example, {z}, {y, x}];
compareBasis[{x^2/a + y, x y + b}, {}, {x, y}];
compareBasis[{x - y, y - z, x y - a}, {y, x}, {z}];
compareBasis[{x - y, x y - z}, {x}, {y, z}];
compareBasis[{x - y}, {x}, {y}];
compareBasis[{x, x + 1}, {x}, {y}];

system = BuildEliminationSystems[{x^2 - a, x - y}, {x}, {y}, drl];
check["elimination support", Last[system] === {{y^2, 1}}];
check["coefficient order", ReconstructEliminationSystems[system, silent, keep,
    "TakeTerms" -> {{2, 1, 2}}] === {{-a, 1, -a}}];
scaled = ReconstructEliminationSystems[system, "TakeTerms" -> {{2}}, "MultiplyOutputBy" -> a,
    "Reconstruct" -> False];
check["deferred coefficients", ReconstructEliminationSystems[scaled, silent, keep,
    "Vector" -> True] === {{-a^2}}];
check["modular reconstruction", ReconstructEliminationSystems[system, silent,
    "Mod" -> True, "FFPrimeNo" -> 17] === {y^2 + (FFPrimeNo[17] - 1) a}];
check["modulus for learning", FindEliminationMonomials[{x + FFPrimeNo[17] y}, {}, {x, y},
    drl, "Modulus" -> FFPrimeNo[17]] === {{x}}];

divide[targets_, ideal_, vars_, opts___] :=
    ReconstructPolynomialRemainder[BuildPolynomialSystem[targets, ideal, vars, drl, opts], silent];
check["block elimination and division", divide[{y^3 + b, y^2, 0}, {x - y, x^2 - a}, {x, y},
    "EliminateVariables" -> {x}] === {a y + b, a, 0}];
check["no surviving relation", divide[{y + b, 0}, {x - y}, {x, y},
    "EliminateVariables" -> {x}] === {y + b, 0}];
check["empty ideal", divide[{x y, x + a, 0}, {}, {x, y}] === {x y, x + a, 0}];
check["unit ideal", divide[{x, 1, 0}, {x, x - a}, {x}] === {0, 0, 0}];
check["unit basis", FindIrreducibleMonomials[{1}, {x}, drl] === {}];
check["positive dimension", FindIrreducibleMonomials[{x y - 1}, {x, y}, drl] === Infinity];
Do[
    system = BuildPolynomialSystem[{0, 0}, ideal, {x, y}, drl, "EliminateVariables" -> elim];
    check["zero-width graph", FFNParsOut[First[system]] === 0];
    check["zero targets", ReconstructPolynomialRemainder[system, silent] === {0, 0}],
    {ideal, {{}, {x - y, y^2 - a}}}, {elim, {{}, {x}}}
];
system = BuildPolynomialSystem[{0, x^2 - a}, {0, x^2 - a}, {x}, drl];
check["zero rows", ReconstructPolynomialRemainder[system, keep, "Vector" -> True, silent] === {{}, {}}];
check["zero remainders", ReconstructPolynomialRemainder[system, silent] === {0, 0}];

(* Inject a rejected sample before real reconstruction to exercise retry and
   graph reuse deterministically, without relying on a particular random point. *)
attempts = 0;
rejectFirst[graph_, params_, opts___Rule] := If[++attempts == 1,
    Message[FF::logerr, "Rejected test sample"]; $Failed,
    FFReconstructFunction[graph, params, opts]
];
system = BuildPolynomialSystem[{x^2}, {x^2 - a}, {x}, drl];
check["sampling retry", SPQR`Private`reconstructCoefficients[First[system], "division",
    system[[2]], rejectFirst, silent, "NThreads" -> 2] === {a} && attempts == 2];
check["output after retry", ReconstructPolynomialRemainder[system, silent] === {a}];

(* Every row of a multiplication matrix must represent target*basis[[i]].
   Cross-multiply to check rational targets with an independent polynomial reduction. *)
checkMatrices[ideal_, vars_, basis_, targets_] := Module[
    {gb, data, targetData, matrices, remainders, coefficients, expected, t},
    gb = reference[ideal, vars];
    data = BuildCompanionMatrices[ideal, vars, basis, drl];
    targetData = BuildTargetCompanionMatrices[targets, data];
    matrices = ReconstructTargetCompanionMatrices[targetData, silent, keep, "cmat" -> True];
    remainders = ReconstructTargetCompanionMatrices[targetData, silent, keep];
    check["unit row", zeroQ[remainders - matrices[[All, First@FirstPosition[basis, 1, Missing[], {1}]]] . basis]];
    check["multiplication matrices", zeroQ[Table[
        normalForm[Numerator[Together[targets[[i]] basis[[k]] - matrices[[i, k]] . basis]], gb, vars],
        {i, Length[targets]}, {k, Length[basis]}]]];
    coefficients = ReconstructCharacteristicPolynomials[BuildCharacteristicPolynomials[targetData], silent];
    expected = CoefficientList[CharacteristicPolynomial[#, t], t] & /@ matrices;
    check["characteristic polynomials", zeroQ[coefficients - expected]]
];
checkMatrices[{x^2, y^2}, {x, y}, {1, y, x, x y}, {1, 0, x y, x, 1/(1 + x), (x + y + 2)^-2}];
checkMatrices[{x^2 - a}, {x}, {x, 1}, {a, x^3, 1/x, x^3, 1/(x + 1/(a + x)^2)}];
checkMatrices[{x - a, y - x}, {x, y}, {1}, {x, y, x y, 1/(1 + x)}];
data = BuildCompanionMatrices[{x^2 - 1}, {x}, {x, 1}, drl];
check["singular denominator", Quiet[BuildTargetCompanionMatrices[{1/(1 + x)}, data]] === $Failed];
check["reuse after failure", ReconstructTargetCompanionMatrices[
    BuildTargetCompanionMatrices[{1/(2 + x)}, data], silent] === {2/3 - x/3}];
check["determinant", SPQRDet[{{2, 3}, {4, 5}}, silent] === -2];
check["cleanup", FFAllAlgs[] === {}];

Print[passed, " checks passed, ", Length[failures], " failed."];
Exit[If[failures === {}, 0, 1]];
