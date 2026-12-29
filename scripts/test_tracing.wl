(* Run WolframKernel -noprompt -script scripts/test_tracing.wl.
   Use the configured FiniteFlow32 installation and this SPQR checkout. *)
Needs["FiniteFlow32`"];
If[!NameQ["FiniteFlow32`FFSetTracing"] || !IntegerQ[FiniteFlow32`FFPrimeNo[0]],
    Print["This test needs FiniteFlow32 with tracing."]; Exit[1]];
stageFile = CreateTemporary[];
SetEnvironment[{"FINITEFLOW32_MSOLVE_BACKEND" -> "direct",
    "FINITEFLOW32_MSOLVE_DIRECT_MODE" -> "persistent",
    "FINITEFLOW32_MSOLVE_WORKER_POOL_SIZE" -> "1",
    "FINITEFLOW32_MSOLVE_WORKER_IDLE_TIMEOUT_MS" -> "-1",
    "FINITEFLOW32_MSOLVE_WORKER_MAX_REQUESTS" -> "100000",
    "FINITEFLOW32_MSOLVE_THREADS" -> "1", "FINITEFLOW32_TRACE_F4" -> stageFile}];
Get[FileNameJoin[{DirectoryName[$InputFileName, 2], "Kernel", "SPQR.wl"}]];
If[!MemberQ[$Packages, "SPQR`"], Print["Failed to load SPQR."]; Exit[1]];
Begin["SPQRTracingTests`"];
SeedRandom[89143];
passed = 0; failures = {};
check[label_, expr_] := If[TrueQ[expr], passed++, Print["FAIL ", label]; AppendTo[failures, label]];
order = "MonomialOrder" -> DegreeReverseLexicographic;
options = {"PrintDebugInfo" -> 0, "DeleteGraph" -> False, "NThreads" -> 1};
log = Environment["FINITEFLOW32_TRACE_F4"];
stages[] := Flatten[StringCases[Import[log, "Lines"], "stage=" ~~ (s : Except[" "] ..) :> s]];
mark[] := (before = Length[stages[]]);
new[] := Drop[stages[], before];
only[stage_] := With[{s = new[]}, s =!= {} && Union[s] === {stage}];
learned = {"learn", "provisional", "probe", "probe", "ready"};
enabledDuringReconstruction[] := MatchQ[new[], {"learn", "probe", "probe", "ready", "apply"..}];

ideal = {x^2 + a y, x y + b};
vars = {x, y};
point = {7, 11};
ordinary = {{1, {7, 11}}, {2, {13, 17}}, {3, {19, 23}}};
mat = {{0, -a, 0}, {0, 0, -b}, {1, 0, 0}};
Do[
    check[{fn, "default"}, ("Tracing" /. Options[fn]) === True],
    {fn, {BuildTargetCompanionMatrices, BuildCompanionMatrices, BuildEliminationSystems,
          FindEliminationMonomials, BuildPolynomialSystem}}];
check["invalid flag", Quiet[BuildPolynomialSystem[{x}, ideal, vars, order, "Tracing" -> 0]] === $Failed];
check["no allocation on invalid flag", FFAllAlgs[] === {}];
mark[];
check["determinant default", ("Tracing" /. Options[SPQRDet]) === Automatic];
Do[check[{"determinant", mode},
    SPQRDet[{{a, 2}, {3, 5}}, "Tracing" -> mode, "PrintDebugInfo" -> 0] === 5 a - 6],
    {mode, {False, True}}];
check["determinant forwards tracing", Quiet[SPQRDet[{{a}}, "Tracing" -> 0]] === $Failed];
check["determinant needs no msolve probes", new[] === {} && FFAllAlgs[] === {}];
(* Force an independently supplied staircase with the right cardinality but
   the wrong exponents. The worker must see it before the graph is rejected. *)
mark[];
wrong = Block[{SPQR`FindIrreducibleMonomials = Function[Null, {x^2,x,1}]},
    Quiet[BuildTargetCompanionMatrices[{x}, ideal, vars, order]]];
check["wrong independent staircase", wrong === $Failed && MemberQ[new[], "staircase-miss"] &&
    FreeQ[new[], "ready" | "apply"]];
check["no allocation after rejection", FFAllAlgs[] === {}];

mark[];
sys = BuildTargetCompanionMatrices[{x}, ideal, vars, order];
check["independent staircase", ListQ[sys] && sys[[2]] === {a,b} && sys[[3]] === {x,y,1}];
check["native companion learning and validation", new[] === learned];
mark[];
check["no automatic probe calls", SPQRTraceProbes[sys] === {} && new[] === {}];
check["duplicate field rejected", Quiet[SPQRTraceProbes[sys, {{1, point}, {1, point}}]] === $Failed];
check["bad point rejected", Quiet[SPQRTraceProbes[sys, {{1, {7}}}]] === $Failed && new[] === {}];
mark[];
samples = SPQRTraceProbes[sys, ordinary];
check["custom probes", samples === Map[Function[row, {First[row], Last[row],
    Mod[Flatten[mat /. Thread[{a,b} -> Last[row]]], FFPrimeNo[First[row]]]}], ordinary]];
check["explicit samples replay the learned trace", new[] === ConstantArray["apply", 3]];
mark[];
check["single explicit sample", SPQRTraceProbes[sys, Take[ordinary, 1]] === Take[samples, 1] &&
    new[] === {"apply"}];
mark[];
check["automatic remains a no-op", SPQRTraceProbes[sys, Automatic] === {} && new[] === {}];
check["untraced companion", ReconstructTargetCompanionMatrices[sys, options,
    "cmat" -> True, "Tracing" -> False] === {mat}];
check["fresh solves", only["bypass"]];
mark[];
check["traced companion", ReconstructTargetCompanionMatrices[sys, options,
    "cmat" -> True] === {mat}];
check["restored without duplicate probes", only["apply"]];
char = BuildCharacteristicPolynomials[sys];
mark[];
check["untraced characteristic", ReconstructCharacteristicPolynomials[char, options,
    "Tracing" -> False] === {{a b,0,0,-1}}];
check["characteristic bypass", only["bypass"]];
mark[];
check["traced characteristic", ReconstructCharacteristicPolynomials[char, options] === {{a b,0,0,-1}}];
check["characteristic restored", only["apply"]];
FFDeleteGraph[First[sys]];

mark[];
cm = BuildCompanionMatrices[ideal, vars, order, "Tracing" -> False];
check["disable at source", only["bypass"]];
mark[];
check["untraced probe", SPQRTraceProbes[cm] === {} && new[] === {}];
check["explicit untraced sample", Length[SPQRTraceProbes[cm, Take[ordinary, 1]]] === 1 &&
    new[] === {"bypass"}];
mark[];
sys = BuildTargetCompanionMatrices[{x^3}, cm];
check["reused companion", ReconstructTargetCompanionMatrices[sys, options] === {a b}];
check["inherited bypass", only["bypass"]];
mark[];
check["explicit enable", ReconstructTargetCompanionMatrices[sys, options, "Tracing" -> True] === {a b}];
check["enable starts native learning", enabledDuringReconstruction[]];
mark[];
FFGraphOutput[First[sys], First[sys[[4]]]];
check["restored untraced flag", FFGraphEvaluate[First[sys], point] === Flatten[(a b /. Thread[{a,b}->point]) IdentityMatrix[3]] &&
     only["bypass"]];
mark[];
check["re-enable reuses native trace",
    ReconstructTargetCompanionMatrices[sys, options, "Tracing" -> True] === {a b} &&
    only["apply"]];
mark[];
check["inherited bypass after re-enable", ReconstructTargetCompanionMatrices[sys, options] === {a b} &&
    only["bypass"]];
FFDeleteGraph[First[sys]];

Do[
    mark[];
    sys = BuildPolynomialSystem[{x^3, y^3}, ideal, vars, order, "Tracing" -> mode];
    check[{"division learning", mode}, If[mode, new[] === learned, only["bypass"]]];
    mark[];
    check[{"division", mode}, ReconstructPolynomialRemainder[sys, options] === {a b, -b^2/a}];
    check[{"division worker", mode}, If[mode, only["apply"], only["bypass"]]];
    mark[];
    check[{"division override", mode}, ReconstructPolynomialRemainder[sys, options, "Tracing" -> !mode] === {a b, -b^2/a}];
    check[{"division override worker", mode}, If[mode, only["bypass"], enabledDuringReconstruction[]]];
    FFDeleteGraph[First[sys]];
    mark[];
    sys = BuildEliminationSystems[ideal, {}, vars, order, "Tracing" -> mode];
    check[{"GB learning", mode}, If[mode, new[] === learned, only["bypass"]]];
    mark[];
    gb = ReconstructEliminationSystems[sys, options];
    check[{"GB", mode}, Sort[gb] === Sort[{x^2+a y,x y+b,y^2-(b/a)x}]];
    check[{"GB worker", mode}, If[mode, only["apply"], only["bypass"]]];
    mark[];
    check[{"GB override", mode}, ReconstructEliminationSystems[sys, options, "Tracing" -> !mode] === gb];
    check[{"GB override worker", mode}, If[mode, only["bypass"], enabledDuringReconstruction[]]];
    FFDeleteGraph[First[sys]],
    {mode, {False,True}}];

mark[];
sys = BuildPolynomialSystem[{y^3 + b}, {x - y, x^2 - a}, vars, order, "EliminateVariables" -> {x}, "Tracing" -> False];
check["eliminated division", ReconstructPolynomialRemainder[sys, "PrintDebugInfo" -> 0] === {a y + b}];
check["both elimination stages bypass", only["bypass"]];
sys = BuildTargetCompanionMatrices[{1/x, x^3}, ideal, vars, order];
check["mixed rational targets", ReconstructTargetCompanionMatrices[sys, "PrintDebugInfo" -> 0] === {-y/b, a b}];
sys = BuildCompanionMatrices[{x^2-2}, {x}, order];
check["no physical parameters", ListQ[sys] && SPQRTraceProbes[sys] === {}];
FFDeleteGraph[First[sys]];
sys = BuildTargetCompanionMatrices[{x}, ideal, vars, order];
recovered = SPQRTraceProbes[sys, Prepend[Rest[ordinary] ~Join~ {{4,point}}, {1, {0,3}}]];
check["explicit samples skip rejected points", ListQ[recovered] && recovered[[All,1]] === {2,3,4}];
FFDeleteGraph[First[sys]];
mark[];
(* Any Wolfram-side scheduling would trigger this sentinel during construction
   or reconstruction. Validation should finish before the builder returns. *)
calls = 0;
result = Block[{FiniteFlow32`FFGraphEvaluate = Function[Null, calls++; $Failed]},
    sys = BuildTargetCompanionMatrices[{x^3}, ideal, vars, order];
    check["builder returns a validated trace", new[] === learned];
    mark[];
    ReconstructTargetCompanionMatrices[sys, options]];
check["no Wolfram-side scheduling", calls === 0 && result === {a b}];
check["native replay after learning", only["apply"]];
mark[];
check["failed override", Quiet[ReconstructTargetCompanionMatrices[sys, options,
    "Tracing" -> False, "MaxDegree" -> 0]] === $Failed];
check["failed override bypass", only["bypass"]];
mark[];
check["restored after failed override", ReconstructTargetCompanionMatrices[sys, options] === {a b} &&
    only["apply"]];
FFDeleteGraph[First[sys]];
check["graphs released", FFAllAlgs[] === {}];
Print[passed, " tracing checks passed, ", Length[failures], " failed."];
DeleteFile[log];
Exit[If[failures === {}, 0, 1]];
