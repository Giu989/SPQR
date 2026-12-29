(* ::Package:: *)

(* ::Title:: *)
(*Target companion matrices and reconstruction*)


(* Every consumer of a companion system shares its graph. Give intermediate
   nodes fresh names so that a later calculation can reuse earlier outputs. *)
matrixNode[graph_, algorithm_, args___] := Module[{node = ToString[Unique["matrix$"]]},
	If[!TrueQ[algorithm[graph, node, args]], Throw[$Failed, matrixFailure]];
	node
];

matrixOutput[graph_, node_] := If[FFGraphOutput[graph, node] === $Failed,
	Throw[$Failed, matrixFailure]
];


BuildTargetCompanionMatrices::singular = "A denominator is not invertible in the quotient ring.";
BuildTargetCompanionMatrices::params = "The target parameters `1` are missing. Pass \"ExtraParams\" -> `1` to BuildCompanionMatrices.";
BuildTargetCompanionMatrices::target = "Expected a rational function of the variables and parameters, received `1`.";
BuildTargetCompanionMatrices::irreds = BuildCompanionMatrices::irreds;
Options[BuildTargetCompanionMatrices] = Options[BuildCompanionMatrices];

BuildTargetCompanionMatrices[targets_List, ideal_List, vars_List, _?legacyBasisQ, opts : OptionsPattern[]] := (
	Message[BuildTargetCompanionMatrices::irreds];
	BuildTargetCompanionMatrices[targets, ideal, vars, opts]
);
BuildTargetCompanionMatrices[targets_List, ideal_List, vars_List, opts : OptionsPattern[]] := Module[
	{extra = OptionValue["ExtraParams"], debug = OptionValue["PrintDebugInfo"], polys, known, data, result},
	If[!validOptionsQ[BuildTargetCompanionMatrices, {opts}], Return[$Failed]];
	polys = Select[targets, PolynomialQ[#, vars] &];
	If[Length[polys] == Length[targets],
		Return[polynomialMatrices[polys, ideal, vars, extra, debug, OptionValue["Tracing"]]]];

	(* Quotient denominators require a checked inverse. In a mixed batch,
	   get the variable matrices and all polynomial targets in one division
	   and seed the existing expression builder with both sets of nodes. *)
	If[!ListQ[extra], Message[BuildPolynomialSystem::input]; Return[$Failed]];
	known = DeleteDuplicates[Join[vars, polys]];
	extra = Join[Complement[Variables[targets], vars], extra];
	data = polynomialMatrices[known, ideal, vars, extra, debug, OptionValue["Tracing"]];
	If[data === $Failed, Return[$Failed]];
	result = matrixExpressions[targets, data, known];
	If[result === $Failed, FFDeleteGraph[First[data]]];
	result
];

(* Solve A x - y = 0 for x. The learned row order may differ from the
   variable order, so put the rows of the inverse back in basis order. *)
inverseMatrixNode[graph_, input_, minusIdentity_, n_] := Module[
	{indices, augmented, nonzero, learn, positions, columns, solver, rows},
	indices = Partition[Range[n^2], n];
	augmented = matrixNode[graph, FFAlgTake, {input, minusIdentity},
		Flatten[Join[Map[{1, #} &, indices, {2}], Map[{2, #} &, indices, {2}], 2], 1]];
	nonzero = matrixNode[graph, FFAlgNonZeroes, {augmented}];
	matrixOutput[graph, nonzero];
	learn = FFNonZeroesLearn[graph];
	If[!ListQ[learn], Throw[$Failed, matrixFailure]];
	positions = "NonZero" /. learn;
	columns = ArrayReshape[SparseArray[Thread[positions -> 1], {2 n^2}], {n, 2 n}]["AdjacencyLists"];
	solver = matrixNode[graph, FFAlgNodeSparseSolver, {nonzero}, columns, Range[2 n]];
	If[FFSolverOnlyHomogeneous[graph, solver] === $Failed, Throw[$Failed, matrixFailure]];
	matrixOutput[graph, solver];
	learn = FFSparseSolverLearn[graph, Range[2 n]];
	If[!ListQ[learn] || Sort["DepVars" /. learn] =!= Range[n] ||
			("IndepVars" /. learn) =!= Range[n + 1, 2 n],
		Message[BuildTargetCompanionMatrices::singular];
		Throw[$Failed, matrixFailure]
	];
	rows = indices[[InversePermutation["DepVars" /. learn]]];
	matrixNode[graph, FFAlgTake, {solver}, {1, #} & /@ Flatten[rows]]
];


BuildTargetCompanionMatrices[_, $Failed] := $Failed;
BuildTargetCompanionMatrices[targets_List, data : {_, _List, _List, _List, vars_List}] :=
	matrixExpressions[targets, data, vars];

matrixExpressions[targets_, {graph_, params_, basis_, nodes_, vars_}, known_] := Module[
	{extra, n = Length[basis], build, multiply, power, outputs, variablePattern, diagonal, checkedInput},
	extra = Complement[Variables[targets], vars, params];
	If[extra =!= {}, Message[BuildTargetCompanionMatrices::params, extra]; Return[$Failed]];
	If[Length[nodes] =!= Length[known] || n == 0, Return[$Failed]];

	(* Cache common subexpressions within this graph only. Scalars act as
	   multiples of the identity. Matrix powers use repeated squaring. *)
	variablePattern = Alternatives @@ vars;
	diagonal = Flatten[IdentityMatrix[n]];
	MapThread[(build[#1] = #2) &, {known, nodes}];
	(* Scalar matrices also depend on the dimension of the quotient. Keep
	   a checked companion node upstream even for a constant target. *)
	checkedInput := checkedInput = matrixNode[graph, FFAlgTake, {"in", First[nodes]},
		{1, #} & /@ Range[Length[params]]];
	multiply[left_, right_] := matrixNode[graph, FFAlgMatMul, {left, right}, n, n, n];
	power[node_, 1] := node;
	power[node_, k_Integer] := power[node, k] = Module[{half, square},
		half = power[node, Quotient[k, 2]];
		square = multiply[half, half];
		If[OddQ[k], multiply[square, node], square]
	];
	build[expr_] := build[expr] = Which[
		FreeQ[expr, variablePattern],
			matrixNode[graph, FFAlgRatExprEval, {checkedInput}, params, expr diagonal],
		Head[expr] === Plus,
			matrixNode[graph, FFAlgAdd, build /@ (List @@ expr)],
		Head[expr] === Times,
			Fold[multiply, build /@ (List @@ expr)],
		MatchQ[expr, Power[_, _Integer]],
			If[expr[[2]] < 0,
				inverseMatrixNode[graph, power[build[expr[[1]]], -expr[[2]]], build[-1], n],
				power[build[expr[[1]]], expr[[2]]]
			],
		True,
			Message[BuildTargetCompanionMatrices::target, expr];
			Throw[$Failed, matrixFailure]
	];
	Catch[
		outputs = build /@ targets;
		If[outputs =!= {}, matrixOutput[graph, Last[outputs]]];
		{graph, params, basis, outputs, vars},
		matrixFailure
	]
];


Options[ReconstructTargetCompanionMatrices] = {
	"cmat" -> False, "DeleteGraph" -> True, "Vector" -> False, "PrintDebugInfo" -> 1,
	"MaxPrimes" -> 200, "MaxDegree" -> 1000, "NThreads" -> FFNThreads, "Tracing" -> Automatic
};
ReconstructTargetCompanionMatrices[$Failed, OptionsPattern[]] := $Failed;
ReconstructTargetCompanionMatrices[{graph_, params_List, basis_List, nodes_List, _List}, OptionsPattern[]] := Module[
	{n = Length[basis], count = Length[nodes], full = OptionValue["cmat"], row, output, result},
	result = Catch[
		If[count == 0, Throw[{}, matrixFailure]];
		output = If[full,
			matrixNode[graph, FFAlgChain, nodes],
			(* Row i is the normal form of target times basis[[i]]. *)
			row = FirstPosition[basis, 1, Missing[], {1}];
			If[MissingQ[row], Throw[$Failed, matrixFailure]];
			matrixNode[graph, FFAlgTake, nodes, Tuples[{Range[count], (First[row] - 1) n + Range[n]}]]
		];
		matrixOutput[graph, output];
		reconstructCoefficients[graph, output, params, FFReconstructFunction, "Tracing" -> OptionValue["Tracing"], "MaxDegree" -> OptionValue["MaxDegree"],
			"MaxPrimes" -> OptionValue["MaxPrimes"], "PrintDebugInfo" -> OptionValue["PrintDebugInfo"],
			"NThreads" -> OptionValue["NThreads"]],
		matrixFailure
	];
	If[OptionValue["DeleteGraph"], FFDeleteGraph[graph]];
	If[!ListQ[result] || Length[result] =!= count If[full, n^2, n], Return[$Failed]];
	Which[
		count == 0, {},
		full, ArrayReshape[result, {count, n, n}],
		OptionValue["Vector"], Partition[result, n],
		True, Partition[result, n] . basis
	]
];
