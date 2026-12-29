(* ::Package:: *)

BuildCompanionMatrices::basis = "Expected a nonempty finite basis of standard monomials consistent with the ideal and variable order.";
BuildCompanionMatrices::irreds = "The positional irreds argument is deprecated and ignored. The basis is determined by msolve and returned in part 3 of the result.";
Options[BuildCompanionMatrices] = {"MonomialOrder" -> Lexicographic, "PrintDebugInfo" -> 0, "ExtraParams" -> {}, "Tracing" -> True};

(* Distinguish an old positional basis from options supplied as a list. *)
legacyBasisQ[expr_] := expr === {} || !OptionQ[expr];

BuildCompanionMatrices[ideal_List, vars_List, _?legacyBasisQ, opts : OptionsPattern[]] := (
    Message[BuildCompanionMatrices::irreds];
    BuildCompanionMatrices[ideal, vars, opts]
);
BuildCompanionMatrices[ideal_List, vars_List, opts : OptionsPattern[]] := Module[{},
    If[!validOptionsQ[BuildCompanionMatrices, {opts}], Return[$Failed]];
    polynomialMatrices[vars, ideal, vars, OptionValue["ExtraParams"], OptionValue["PrintDebugInfo"], OptionValue["Tracing"]]
];

(* Each block consists of NF(t b) for b in the msolve basis. Include the
   basis and its border even if the requested targets are all constants.
   A new standard monomial on the border fails PolyDiv's support check. *)
polynomialMatrices[polys_, ideal_, vars_, extra_, debug_, tracing_] := Module[
    {basis, blocks, contents, targets, system, graph, learned, n, columns, rowIndex,
     checks, indices, nodes, result},
    basis = FindIrreducibleMonomials[ideal, vars, "MonomialOrder" -> DegreeReverseLexicographic];
    If[basis === $Failed, Return[$Failed]];
    If[vars === {} || !ListQ[basis] || basis === {},
        Message[BuildCompanionMatrices::basis]; Return[$Failed]];
    blocks = Table[Expand[t #] & /@ basis, {t, polys}];
    (* Reject a vanishing generator factor in the coefficient node, before
       calling msolve. Share rows between products and guards. *)
    contents = FactorTermsList[Numerator[Together[#]], vars][[2]] & /@ ideal;
    targets = DeleteDuplicates[Join[Flatten[blocks, 1], basis,
        Flatten[Outer[Times, vars, basis]], 1 / Select[contents, !NumberQ[#] &]]];
    system = BuildPolynomialSystem[targets, ideal, vars, "MonomialOrder" -> DegreeReverseLexicographic,
        "ExtraParams" -> extra, "PrintDebugInfo" -> debug, "Tracing" -> tracing,
        "StandardMonomials" -> (Exponent[#, vars] & /@ basis)];
    If[system === $Failed, Return[$Failed]];
    graph = First[system];
    learned = divisionBasis[system];
    If[Sort[learned] =!= Sort[basis],
        FFDeleteGraph[graph]; Message[BuildCompanionMatrices::basis]; Return[$Failed]];
    n = Length[basis];
    columns = Lookup[AssociationThread[learned -> Range[n]], basis];
    rowIndex = AssociationThread[targets -> Range[Length[targets]]];
    (* NF(b) has coefficient 1 at b while b is standard and 0 otherwise.
       Invert just these entries to detect dimension loss or a basis change. *)
    checks = {#, -1} & /@ ((Lookup[rowIndex, basis] - 1) n + columns);
    If[FFAlgNodePowerMod[graph, "basisCheck", "division", checks] =!= True,
        FFDeleteGraph[graph]; Return[$Failed]];
    result = Catch[
        nodes = Table[
            indices = Flatten[Outer[Plus, (Lookup[rowIndex, block] - 1) n, columns]];
            matrixNode[graph, FFAlgTake, {"division", "basisCheck"}, {1, #} & /@ indices],
            {block, blocks}];
        matrixOutput[graph, If[nodes === {}, "basisCheck", Last[nodes]]];
        {graph, system[[2]], basis, nodes, vars},
        matrixFailure
    ];
    If[result === $Failed, FFDeleteGraph[graph]];
    result
];
