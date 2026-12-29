(* ::Package:: *)

(* Shared FiniteFlow32 graph and order conventions. *)
SPQRGraph::order = "`1` requires \"MonomialOrder\" -> DegreeReverseLexicographic. FiniteFlow32 does not support `2`.";
validOptionsQ[function_, options_List] := Module[{order},
    If[AnyTrue[Keys[Flatten[options]], Options[function, #] === {} &], Return[False]];
    If[MemberQ[Keys[Options[function]], "Tracing"] &&
        !validTracingQ[OptionValue[function, options, "Tracing"]], Return[False]];
    order = OptionValue[function, options, "MonomialOrder"];
    If[order === DegreeReverseLexicographic || order === "DegreeReverseLexicographic",
        True,
        Message[SPQRGraph::order, function, order]; False
    ]
];

(* Include symbols of rational coefficients, including those in denominators.
   Reconstruction also needs input coordinates for constant systems. *)
systemParameters[polys_, vars_, extra_List : {}] := Module[{params},
    params = DeleteDuplicates[Join[Complement[Variables[polys], vars], extra]];
    While[Length[params] < 2, AppendTo[params, Unique[extraparam]]];
    params
];

newGraph[params_List] := Module[{graph = ToString[Unique[SPQRGraph]]},
    If[FFNewGraph[graph, "in", params] =!= True, FFDeleteGraph[graph]; Return[$Failed]];
    graph
];

(* A specialization can change the support learned by a GB or division node.
   FiniteFlow32 rejects such samples. If reconstruction runs out of points,
   changing the graph output clears its sample cache without relearning nodes. *)
SPQRGraph::recon = "FiniteFlow32 could not reconstruct graph `1` (result `2`).";
reconstructCoefficients[graph_, node_, params_, algorithm_, opts___Rule] := Module[
    {options = DeleteCases[{opts}, "Tracing" -> _], mode = Lookup[Association[opts], "Tracing", Automatic]},
    If[mode === Automatic, Return[reconstructAttempt[graph, node, params, algorithm, options]]];
    If[!validTracingQ[mode], Return[$Failed]];
    (* FF32 handles learning and cache invalidation. Restore the per-node
       defaults even if reconstruction fails or is aborted. *)
    Internal`WithLocalSettings[
        Null,
        If[FFSetTracing[graph, mode] === True,
            reconstructAttempt[graph, node, params, algorithm, options], $Failed],
        FFSetTracing[graph, Automatic]
    ]
];
reconstructAttempt[graph_, node_, params_, algorithm_, options_List] := Module[
    {values, rejected = False},
    Quiet[Check[values = algorithm[graph, params, Sequence @@ options], rejected = True, FF::logerr], FF::logerr];
    If[!ListQ[values] && (rejected || values === FFMissingPoints),
        If[FFGraphOutput[graph, "in"] === $Failed || FFGraphOutput[graph, node] === $Failed,
            Return[$Failed]];
        values = algorithm[graph, params, "MaxSingularPoints" -> 2, "NThreads" -> 1,
            Sequence @@ DeleteCases[options, "NThreads" -> _]]
    ];
    If[ListQ[values], values, Message[SPQRGraph::recon, graph, values]; $Failed]
];

(* DistributedTermsList chooses a variable permutation without computing a basis. *)
Options[SortVariables] = {"MonomialOrder" -> Lexicographic};
SortVariables[ideal_List, vars_List, opts : OptionsPattern[]] := Module[{},
    If[!validOptionsQ[SortVariables, {opts}], Return[$Failed]];
    Last[GroebnerBasis`DistributedTermsList[ideal, vars, MonomialOrder -> DegreeReverseLexicographic,
        CoefficientDomain -> RationalFunctions, Sort -> True]]
];

(* Enumerate the staircase of a zero-dimensional leading ideal. *)
standardMonomials[leading_List, vars_List] := Module[
    {n = Length[vars], exps, frontier, result = {}, units, standardQ},
    If[MemberQ[leading, 1], Return[{}]];
    If[vars === {}, Return[{1}]];
    exps = Exponent[#, vars]& /@ leading;
    units = IdentityMatrix[n];
    If[!AllTrue[units, Function[e, AnyTrue[exps, # === Total[#] e &]]],
        Return[Infinity]];
    standardQ[v_] := NoneTrue[exps, And @@ Thread[v >= #] &];
    frontier = {ConstantArray[0, n]};
    While[frontier =!= {},
        result = Join[result, frontier];
        frontier = Select[DeleteDuplicates[Flatten[Table[v + e, {v, frontier}, {e, units}], 1]], standardQ];
    ];
    MonomialList[Total[(Times @@ (vars^#))& /@ result], vars, DegreeReverseLexicographic]
];

Options[FindIrreducibleMonomials] = {"MonomialOrder" -> Lexicographic, "Sort" -> False};
FindIrreducibleMonomials[ideal_List, variables_List, opts : OptionsPattern[]] := Module[
    {sort, vars, generators, leading, basis},
    If[!validOptionsQ[FindIrreducibleMonomials, {opts}], Return[$Failed]];
    If[!MatchQ[variables, {___Symbol}] || !DuplicateFreeQ[variables],
        Message[BuildEliminationSystems::vars]; Return[$Failed]];
    sort = OptionValue["Sort"];
    vars = If[sort, SortVariables[ideal, variables, "MonomialOrder" -> DegreeReverseLexicographic], variables];
    (* LeadingMonomials requires generators and variables. In a ring with
       no variables, any nonzero generator is a unit. *)
    generators = DeleteCases[Together /@ ideal, 0];
    leading = Which[
        generators === {}, {},
        vars === {}, {1},
        True, FiniteFlow32`LeadingMonomials[generators, vars,
            MonomialOrder -> "DegreeReverseLexicographic"]
    ];
    If[!ListQ[leading], Return[$Failed]];
    basis = standardMonomials[leading, vars];
    If[sort, {basis, vars}, basis]
];
