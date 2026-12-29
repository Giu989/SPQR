(* ::Package:: *)

(* FiniteFlow32 flattens the coefficient rows in target order, on the union of
   all remainder supports. Retain the public j[...] exponent-vector metadata. *)
divisionData[graph_, params_, targets_, vars_, basis_] := {
    graph, params,
    {"DepVars" -> Array[targ, Length[targets]],
     "IndepVars" -> (j @@ Exponent[#, vars] & /@ basis), "SparseOutput" -> False},
    vars
};

divisionBasis[system_] := ("IndepVars" /. system[[3]]) /.
    j[exp__] :> Times @@ (system[[4]]^{exp});

(* The division node requires at least one target term. A zero-width output
   also keeps the graph consistent with the metadata for an all-zero batch. *)
zeroDivision[graph_] := If[FFAlgRatNumEval[graph, "division", {}] === True &&
    FFGraphOutput[graph, "division"] =!= $Failed, {}, $Failed];

(* With no relations the remainder is the input itself. A zero ideal cannot
   be submitted to msolve, so supply the coefficients directly in this case. *)
identityDivision[graph_, params_, targets_, vars_] := Module[{rules, exps, basis, coeffs},
    rules = CoefficientRules[#, vars, DegreeReverseLexicographic] & /@ targets;
    exps = Union @@ (Keys /@ rules);
    If[exps === {}, Return[zeroDivision[graph]]];
    basis = MonomialList[Total[Times @@ (vars^#) & /@ exps], vars, DegreeReverseLexicographic];
    exps = Exponent[#, vars] & /@ basis;
    coeffs = Flatten[Lookup[Association[#], exps, 0] & /@ rules];
    If[FFAlgRatFunEval[graph, "division", {"in"}, params, Together /@ coeffs] =!= True ||
       FFGraphOutput[graph, "division"] === $Failed, Return[$Failed]];
    basis
];

(* Feed the block GB node straight into the division node. This keeps all
   intermediate coefficients in the finite field at each sample. *)
eliminatedDivision[data_, targets_, vars_, tracing_] := Module[
    {graph, params, indices, nodes, support, terms, coeffs, targetPattern, idealPattern, k = 0},
    {graph, params, indices, nodes, support} = data;
    If[support === {}, Return[identityDivision[graph, params, targets, vars]]];
    terms = CoefficientRules[#, vars] & /@ targets;
    coeffs = Together /@ Flatten[Values /@ terms];
    If[coeffs === {}, Return[zeroDivision[graph]]];
    If[FFAlgRatFunEval[graph, "targets", {"in"}, params, coeffs] =!= True, Return[$Failed]];
    targetPattern = Map[{{1, ++k}, Times @@ (vars^First[#])} &, terms, {2}];
    idealPattern = MapThread[{{2, #1}, #2} &, {indices, support}, 2];
    If[FFAlgNodePolyDiv[graph, "division", {"targets", First[nodes]},
            {targetPattern, idealPattern}, vars, "Tracing" -> tracing] =!= True ||
       FFGraphOutput[graph, "division"] === $Failed, Return[$Failed]];
    FFPolyDivLearn[graph, vars]
];

BuildPolynomialSystem::elim = "EliminateVariables must list a proper subset of the variables. Targets must use only the retained variables and parameters.";
BuildPolynomialSystem::input = "Supply a nonempty list of polynomial targets, distinct variable symbols and a list of extra parameters.";
Options[BuildPolynomialSystem] = {"MonomialOrder" -> Lexicographic, "ExtraParams" -> {},
    "EliminateVariables" -> {}, "PrintDebugInfo" -> 0, "Tracing" -> True, "StandardMonomials" -> {}};

BuildPolynomialSystem[targets_List, ideal_List, vars_List, opts : OptionsPattern[]] := Module[
    {extra, elim, generators, graph, params, basis, keep, data, tracing = OptionValue["Tracing"]},
    If[!validOptionsQ[BuildPolynomialSystem, {opts}], Return[$Failed]];
    extra = OptionValue["ExtraParams"];
    elim = OptionValue["EliminateVariables"];
    If[targets === {} || vars === {} || !MatchQ[vars, {__Symbol}] || !DuplicateFreeQ[vars] ||
       !MatchQ[extra, {___Symbol}] || !DisjointQ[vars, extra] || !AllTrue[targets, PolynomialQ[#, vars]&],
        Message[BuildPolynomialSystem::input]; Return[$Failed]];
    If[!ListQ[elim] || !DuplicateFreeQ[elim] || !SubsetQ[vars, elim] ||
       Length[elim] == Length[vars] || !DisjointQ[Variables[targets], elim],
        Message[BuildPolynomialSystem::elim]; Return[$Failed]];
    generators = DeleteCases[Together /@ ideal, 0];
    If[elim === {},
        params = systemParameters[Join[generators, targets], vars, extra];
        graph = newGraph[params];
        If[graph === $Failed, Return[$Failed]];
        basis = Which[
            generators === {}, identityDivision[graph, params, targets, vars],
            AllTrue[targets, Together[#] === 0 &], zeroDivision[graph],
            FFAlgPolyDiv[graph, "division", targets, generators, vars, params,
                MonomialOrder -> "DegreeReverseLexicographic", "Tracing" -> tracing,
                "StandardMonomials" -> OptionValue["StandardMonomials"]] =!= True, $Failed,
            FFGraphOutput[graph, "division"] === $Failed, $Failed,
            True, rememberTracing[graph, tracing]; FFPolyDivLearn[graph, vars]
        ],
        keep = Select[vars, !MemberQ[elim, #]&];
        data = BuildEliminationSystems[generators, elim, keep, "MonomialOrder" -> DegreeReverseLexicographic,
            "Tracing" -> tracing, "ExtraParams" -> Union[extra, Complement[Variables[targets], vars]]];
        If[data === $Failed, Return[$Failed]];
        {graph, params} = data[[1 ;; 2]];
        basis = eliminatedDivision[data, targets, keep, tracing]
    ];
    If[!ListQ[basis], FFDeleteGraph[graph]; Return[$Failed]];
    If[OptionValue["PrintDebugInfo"] > 0,
        Print["Learned ", Length[basis], " remainder monomials for ", Length[targets], " targets."]];
    divisionData[graph, params, targets, vars, basis]
];

Options[ReconstructPolynomialRemainder] = {"Vector" -> False, "PrintDebugInfo" -> 1,
    "DeleteGraph" -> True, "NThreads" -> FFNThreads, "Tracing" -> Automatic};
ReconstructPolynomialRemainder[$Failed, OptionsPattern[]] := $Failed;
ReconstructPolynomialRemainder[system_List, OptionsPattern[]] := Module[
    {graph = First[system], n = Length["DepVars" /. system[[3]]], basis, coeffs, rows},
    If[!FFAlgQ[graph, "in"], Message[FF::nograph, graph]; Return[$Failed]];
    basis = divisionBasis[system];
    coeffs = If[basis === {}, {},
        reconstructCoefficients[graph, "division", system[[2]], FFReconstructFunction, "Tracing" -> OptionValue["Tracing"], "PrintDebugInfo" -> OptionValue["PrintDebugInfo"],
            "MaxPrimes" -> 200, "MaxDegree" -> 1000, "NThreads" -> OptionValue["NThreads"]]];
    If[OptionValue["DeleteGraph"], FFDeleteGraph[graph]];
    If[!ListQ[coeffs] || Length[coeffs] =!= n Length[basis], Return[$Failed]];
    If[basis === {}, Return[ConstantArray[If[OptionValue["Vector"], {}, 0], n]]];
    rows = Partition[coeffs, Length[basis]];
    If[OptionValue["Vector"], rows, rows . basis]
];
