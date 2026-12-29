(* Keep the public system tuples unchanged. The worker owns each F4 trace.
   This table only records the builder's default and which probes SPQR sent. *)
traceGraphs = <||>;
rememberTracing[graph_, mode_, probe_:True] := (
    traceGraphs = KeySelect[traceGraphs, FFAlgQ[#, "in"] &];
    traceGraphs[graph] = {mode, probe, If[mode, {0}, {}]}
);

SPQRGraph::tracing = "Tracing must be True or False.";
validTracingQ[value_] := If[BooleanQ[value], True, Message[SPQRGraph::tracing]; False];

SPQRTraceProbes::points = "Supply {prime index, parameter vector} pairs for distinct fields other than the learning prime.";
SPQRTraceProbes::failed = "Could not obtain three valid probe fields for graph `1`. Rejected points do not count.";
SPQRTraceProbes[$Failed, ___] := $Failed;
SPQRTraceProbes[{graph_, params_List, __}, points_:Automatic] := Module[{state},
    If[!FFAlgQ[graph, "in"], Message[FF::nograph, graph]; Return[$Failed]];
    state = Lookup[traceGraphs, graph, {False, False, {}}];
    If[!First[state], Return[{}]];
    runProbes[graph, params, points, True]
];

(* Call the selected output so companion basis, border and denominator checks
   stay active. Successful calls count once per field. A cold graph that is
   explicitly enabled for reconstruction also needs its first learning call. *)
runProbes[graph_, params_, points_, collect_] := Module[
    {mode, enabled, fields, count = Length[params], width, available, attempts,
     idx, p, x, value, good, results = {}, requested = points =!= Automatic},
    {mode, enabled, fields} = Lookup[traceGraphs, graph, {False, False, {}}];
    If[!enabled || Length[fields] >= 4, Return[{}]];
    width = FFNParsOut[graph];
    available = FFNAvailablePrimes[];
    If[requested && !(ListQ[points] && AllTrue[points, Function[pt,
        MatchQ[pt, {_Integer, _List}] && 0 < First[pt] < available &&
        Length[Last[pt]] == count && VectorQ[Last[pt], IntegerQ]]] &&
        DuplicateFreeQ[First /@ points]),
        Message[SPQRTraceProbes::points]; Return[$Failed]];
    (* Try up to two points per prime and allow a few singular fields. *)
    attempts = If[requested, points, Table[{i, Automatic}, {i, 0, Min[available - 1, 6]}]];
    Do[
        {idx, x} = pt;
        If[MemberQ[fields, idx], Continue[]];
        p = FFPrimeNo[idx];
        Do[
            If[!requested, x = RandomInteger[{1, p-1}, count], x = Mod[x, p]];
            value = Quiet[FFGraphEvaluate[graph, x, "PrimeNo" -> idx], FF::logerr];
            good = ListQ[value] && Length[value] === width && VectorQ[value, IntegerQ];
            If[good,
                AppendTo[fields, idx];
                traceGraphs[graph] = {mode, enabled, fields};
                If[collect, AppendTo[results, {idx, x, value}]];
                Break[]
            ],
            {If[requested || count == 0, 1, 2]}];
        If[Length[fields] >= 4, Break[]],
        {pt, attempts}];
    If[Length[fields] >= 4, results, Message[SPQRTraceProbes::failed, graph]; $Failed]
];

(* Switching policies must also invalidate any cached reconstructed samples.
   FFGraphOutput leaves the learned graph and the worker's trace intact. *)
resetOutput[graph_, node_] := FFGraphOutput[graph, "in"] =!= $Failed &&
    FFGraphOutput[graph, node] =!= $Failed;

withTracing[graph_, node_, params_, requested_, evaluate_Function] := Module[
    {default, mode, changed = False},
    default = First[Lookup[traceGraphs, graph, {False}]];
    mode = If[requested === Automatic, default, requested];
    If[!validTracingQ[mode], Return[$Failed]];
    Internal`WithLocalSettings[
        Null,
        If[mode =!= default,
            If[FFSetTracing[graph, mode] =!= True, Return[$Failed]];
            changed = True;
            If[!resetOutput[graph, node], Return[$Failed]]
        ];
        If[mode && runProbes[graph, params, Automatic, False] === $Failed,
            If[FFSetTracing[graph, False] =!= True, Return[$Failed]];
            changed = True;
            If[!resetOutput[graph, node], Return[$Failed]]
        ];
        evaluate[],
        If[changed, FFSetTracing[graph, Automatic]; resetOutput[graph, node]]
    ]
];
