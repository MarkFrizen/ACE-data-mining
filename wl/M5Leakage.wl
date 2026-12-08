(* M5Leakage.wl :: Atl`M5` — протокол контроля утечки LT-01…LT-08 и его экспорт в JSON.
   RunLT[state] принимает состояние после M4 и возвращает восемь записей <|ID, Pass, Evidence|>;
   состав и порядок ключей Evidence — часть контракта (читают M7 и таблица 3.2), без Missing
   (сентинелы {0,0,0} и ""). Детектор молчит на любом состоянии после M4, в том числе испорченном
   (сдвинутые признаки, параметры по всей выборке, пустое состояние): утечка видна через
   Pass -> False и счётчики; проверка без сравнённых строк даёт Pass -> False (исключение — LT-04 при
   пустом test, его проваливает LT-07). Оракулы независимы: LT-01/02/06 считают ожидания из Raw, LT-04
   пересчитывает статистики train внутри M5. UTF-8 без BOM, LF; Get с CharacterEncoding -> "UTF-8". *)

BeginPackage["Atl`M5`"];

Atl`M5`RunLT::usage = "RunLT[state] возвращает протокол контроля утечки LT-01…LT-08 для состояния state, полученного после M4: ассоциация с ключами \"LT-01\" … \"LT-08\"; каждая запись — <|\"ID\" -> идентификатор, \"Pass\" -> True или False, \"Evidence\" -> ассоциация с числами и именами проверенных столбцов|>.";
Atl`M5`ExportLT::usage = "ExportLT[lt, path] записывает протокол lt (результат RunLT) в файл path в формате JSON и возвращает path.";

Begin["`Private`"];

(* константы: собственный белый список столбцов М5, ключи-не-предикторы и спецификации
   лагов {столбец, k, столбец Raw (2 = ace, 3 = hd)} *)
m5Columns = {"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1", "hd_lag12",
   "roll_mean_3", "cum_season", "month_sin", "month_cos"};
targetKeys = {"Date", "ace", "act"};
lagSpecs = {{"ace_lag1", 1, 2}, {"ace_lag2", 2, 2}, {"ace_lag3", 3, 2},
   {"ace_lag12", 12, 2}, {"hd_lag1", 1, 3}, {"hd_lag12", 12, 3}};

(* сравнение с ожиданием: ожидаемый Missing требует фактического Missing; числа —
   с допуском; разность сначала переводится в машинную точность, иначе сравнение
   точного нуля с допуском даёт N::meprec *)
sameQ[a_, b_] := If[MissingQ[b], MissingQ[a],
   NumericQ[a] && NumericQ[b] && Abs[N[a - b]] <= 10^-9 Max[1., Abs[N[b]]]];

(* число позиций, где факт расходится с ожиданием *)
mismatchCount[actual_, expected_] :=
   Count[Range[Length[expected]], i_ /; ! sameQ[actual[[i]], expected[[i]]]];

(* запись протокола; Pass — строго True или False *)
record[id_, pass_, evidence_] :=
   <|"ID" -> id, "Pass" -> TrueQ[pass], "Evidence" -> evidence|>;

(* индексы разбиения: только целые в диапазоне 1..n (LT-04 и контрольные строки
   LT-03/08; в LT-07 индексы не фильтруются) *)
validIndices[idx_, n_] :=
   Select[If[ListQ[idx], idx, {}], IntegerQ[#] && 1 <= # <= n &];

(* возмущение будущего для контрольной строки t: строки s >= t получают
   ace + 10^6 и hd + 2*10^6 — разные сдвиги, чтобы разности вида ace-hd не сокращались *)
perturb[raw_, t_] := Table[
    If[s >= t, {raw[[s, 1]], raw[[s, 2]] + 10^6, raw[[s, 3]] + 2 10^6}, raw[[s]]],
    {s, Length[raw]}];

(* пересборка признаков из Raw; точечный Quiet: нехронологический Raw испорченного состояния попадает в счётчики, а не в сообщения *)
rebuild[raw_] :=
   Quiet[Normal[Atl`M4`Features[<|"Raw" -> raw|>]["Features"]], Atl`M4`Features::unsorted];

(* вид значения для LT-05: ровно четыре строки-идентификатора *)
kindOf[v_] := If[NumericQ[v], "Number",
    If[MissingQ[v], "Missing", If[FailureQ[v], "Failure", "Other"]]];

(* скалярный и списочный запросы ряда по тройке даты; EventSeries вне области
   даёт Missing без сообщений; "Number" — только когда все элементы числовые *)
scalarKind[ts_, d_] := kindOf[Normal[ts[DateObject[d]]]];
listKind[ts_, d_] := Module[{v = Normal[ts[{DateObject[d]}]]},
    If[MatchQ[v, {__?NumericQ}], "Number",
     If[ListQ[v] && Length[v] >= 1, kindOf[v[[1]]], "Other"]]];

(* тройка даты из абсолютного времени ряда *)
seriesDate[t_] := DateValue[DateObject[t], {"Year", "Month", "Day"}];

(* тройка даты строки; недопустимый индекс даёт сентинел {0,0,0} — Evidence без Missing *)
rowDate[rows_, n_, i_] := If[IntegerQ[i] && 1 <= i <= n, rows[[i, "Date"]], {0, 0, 0}];

(* применение параметров нормализации к значению — конвенция transVal из M4Split.wl
   (MinMax: столбец с Max == Min отображается в 0; Standardize: столбец с SD == 0 — в 0;
   Missing проходит насквозь); обращение p["Max"] и т. п. при отсутствующем ключе
   даёт Missing без сообщений *)
expVal[x_, p_Association, "MinMax"] :=
    If[MissingQ[x], x, If[p["Max"] == p["Min"], 0, (x - p["Min"])/(p["Max"] - p["Min"])]];
expVal[x_, p_Association, "Standardize"] :=
    If[MissingQ[x], x, If[p["SD"] == 0, 0, (x - p["Mean"])/p["SD"]]];

(* ожидаемый лаговый столбец: x(t-k) из Raw, при t<=k — Missing *)
lagColumn[raw_, n_, k_, src_] :=
   Table[If[t <= k, Missing["NotAvailable"], raw[[t - k, src]]], {t, n}];

(* LT-01: фактический лаговый столбец обязан совпасть с ожидаемым; счётчики —
   пары «столбец, строка» с t>k (checked) и t<=k (missing) *)
lt01[rows_, raw_, n_] := Module[{counts},
    counts = Table[
      With[{col = spec[[1]], k = spec[[2]], src = spec[[3]]},
       <|"checked" -> Max[0, n - k], "missing" -> Min[k, n],
         "mism" -> mismatchCount[Table[rows[[t, col]], {t, n}],
           lagColumn[raw, n, k, src]]|>],
      {spec, lagSpecs}];
    With[{ev = <|"Columns" -> First /@ lagSpecs,
        "RowsChecked" -> Total[counts[[All, "checked"]]],
        "MissingChecked" -> Total[counts[[All, "missing"]]],
        "Mismatches" -> Total[counts[[All, "mism"]]]|>},
     record["LT-01", ev["Mismatches"] === 0 && ev["RowsChecked"] > 0, ev]]];

(* LT-02: roll_mean_3 = Mean{x(t-3), x(t-2), x(t-1)} по ACE, при t<4 — Missing *)
lt02[rows_, raw_, n_] := Module[{ev},
    ev = <|"Column" -> "roll_mean_3", "RowsChecked" -> Max[0, n - 3],
       "MissingChecked" -> Min[3, n],
       "Mismatches" -> mismatchCount[Table[rows[[t, "roll_mean_3"]], {t, n}],
         Table[If[t < 4, Missing["NotAvailable"],
           Mean[raw[[t - 3 ;; t - 1, 2]]]], {t, n}]]|>;
    record["LT-02", ev["Mismatches"] === 0 && ev["RowsChecked"] > 0, ev]];

(* ожидаемые параметры столбца: статистика не-Missing train-значений
   (Min/Max либо Mean/SD по методу); пустой train — <||> *)
expectedParams[rows_, col_, method_] := Module[
    {v = DeleteMissing[Lookup[#, col, Missing["KeyAbsent"]] & /@ rows]},
    If[v === {}, <||>,
     If[method === "MinMax", <|"Min" -> Min[v], "Max" -> Max[v]|>,
      <|"Mean" -> Mean[v], "SD" -> StandardDeviation[v]|>]]];

(* параметры столбца совпадают с ожидаемыми: тот же набор ключей (в любом
   порядке) и те же значения *)
paramsMatch[params_, exp_] := Sort[Keys[params]] === Sort[Keys[exp]] &&
    mismatchCount[Lookup[params, Keys[exp], Missing["KeyAbsent"]], Values[exp]] === 0;

(* LT-04: параметры равны независимо пересчитанным статистикам только train-значений
   (оракул внутри М5, не Atl`M4`Normalize) и применены к TestNorm через expVal;
   неизвестный метод — fail-closed (ParamMismatches = Length[m5Columns],
   TestRowsChecked = Length[test], остальные счётчики нулевые) *)
lt04[stateRows_, split_, normParams_, testNorm_] := Module[
    {method = Lookup[normParams, "Method", ""],
     npf = Lookup[normParams, "Features", <||>], known, tr, test,
     mism, tn, cellMism = 0, cellValues},
    known = MemberQ[{"MinMax", "Standardize"}, method];
    tr = validIndices[Lookup[split, "Train", {}], Length[stateRows]];
    test = validIndices[Lookup[split, "Test", {}], Length[stateRows]];
    mism = If[known,
      Count[m5Columns, col_ /; ! paramsMatch[Lookup[npf, col, <||>],
         expectedParams[stateRows[[tr]], col, method]]],
      Length[m5Columns]];
    If[known,
     tn = Normal[testNorm];
     cellMism = Abs[Length[tn] - Length[test]] + Total[Table[
        mismatchCount[Lookup[tn[[i]], m5Columns, Missing["KeyAbsent"]],
         Table[expVal[Lookup[stateRows[[test[[i]]]], col, Missing["KeyAbsent"]],
           Lookup[npf, col, <||>], method], {col, m5Columns}]],
        {i, Min[Length[tn], Length[test]]}]]];
    cellValues = If[known, Flatten[Lookup[#, m5Columns, Missing["KeyAbsent"]] & /@ tn, 1], {}];
    record["LT-04", known && mism === 0 && cellMism === 0,
     <|"Method" -> method, "MethodKnown" -> known,
       "ColumnsChecked" -> Length[m5Columns], "ParamMismatches" -> mism,
       "CellMismatches" -> cellMism, "TestRowsChecked" -> Length[test],
       "TestCellsChecked" -> Count[cellValues, _?NumericQ],
       "TestCellsAboveOne" -> Count[cellValues, x_ /; NumericQ[x] && TrueQ[x > 1]]|>]];

(* запись LT-05 для одного ряда: даты-тройки из самого ряда, четыре запроса вне
   области (AfterLast скаляром и списком, FarAfterLast, BeforeFirst), два контроля
   внутри области; Num/Other — счётчики «число»/«иное» вне области *)
seriesEntry[ts_] := Module[{first, last, aL, fA, bF, kAL, kALL, kFA, kBF, kF, kL},
    first = seriesDate[ts["FirstTime"]];
    last = seriesDate[ts["LastTime"]];
    aL = DatePlus[last, {1, "Month"}];
    fA = DatePlus[last, {10, "Year"}];
    bF = DatePlus[first, {-1, "Month"}];
    kAL = scalarKind[ts, aL];
    kALL = listKind[ts, aL];
    kFA = scalarKind[ts, fA];
    kBF = scalarKind[ts, bF];
    kF = scalarKind[ts, first];
    kL = scalarKind[ts, last];
    <|"Entry" -> <|"FirstDate" -> first, "LastDate" -> last, "AfterLast" -> kAL,
        "AfterLastList" -> kALL, "FarAfterLast" -> kFA, "BeforeFirst" -> kBF,
        "InDomainFirst" -> kF, "InDomainLast" -> kL|>,
      "Num" -> Count[{kAL, kALL, kFA, kBF}, "Number"],
      "Other" -> Count[{kAL, kALL, kFA, kBF}, "Other"]|>];

(* LT-05: оба ряда не экстраполируют — все запросы вне области дают Missing *)
lt05[tsAce_, tsHd_] := Module[{m = Map[seriesEntry, <|"TSAce" -> tsAce, "TSHD" -> tsHd|>], ev, pass},
    ev = <|"Series" -> Map[#Entry &, m],
       "NumericOutOfDomain" -> Total[#Num & /@ Values[m]],
       "OtherOutOfDomain" -> Total[#Other & /@ Values[m]]|>;
    pass = ev["NumericOutOfDomain"] === 0 && ev["OtherOutOfDomain"] === 0 &&
       AllTrue[Values[ev["Series"]],
        #["InDomainFirst"] === "Number" && #["InDomainLast"] === "Number" &];
    record["LT-05", pass, ev]];

(* сумма ACE месяцев сезона (июнь-ноябрь) того же года строго до строки t *)
seasonSum[byYear_, raw_, t_] :=
   Total[raw[[Select[Lookup[byYear, raw[[t, 1, 1]], {}],
      # < t && 6 <= raw[[#, 1, 2]] <= 11 &], 2]]];

(* LT-06: cum_season(t) — сезонная сумма (июнь-ноябрь, тот же год, строго до t)
   при месяце >= 7 и 0 при месяце <= 6; независимый пересчёт группировкой строк
   по году, без опоры на M4 *)
lt06[rows_, raw_, n_] := Module[{byYear = GroupBy[Range[n], raw[[#, 1, 1]] &], ev},
    ev = <|"Column" -> "cum_season", "RowsChecked" -> n,
       "Mismatches" -> mismatchCount[Table[rows[[t, "cum_season"]], {t, n}],
         Table[If[raw[[t, 1, 2]] <= 6, 0, seasonSum[byYear, raw, t]], {t, n}]]|>;
    record["LT-06", ev["Mismatches"] === 0 && ev["RowsChecked"] > 0, ev]];

(* LT-07: разбиение хронологическое — стороны непусты, упорядочены, не пересекаются,
   все индексы целые в 1..n (НЕ фильтруются: нецелый или вне диапазона проваливает
   проверку и остаётся в счётчиках), max train < min test (индексы), год последней
   train-даты <= Boundary < год первой test-даты; дата по недопустимому индексу —
   сентинел {0,0,0}, граница не число — "" *)
lt07[rows_, n_, split_] := Module[
    {boundary = Lookup[split, "Boundary", Missing["KeyAbsent"]],
     train = Lookup[split, "Train", {}], test = Lookup[split, "Test", {}],
     ok, lastTD, firstTD},
    If[! ListQ[train], train = {}];
    If[! ListQ[test], test = {}];
    ok = Length[train] > 0 && Length[test] > 0 && DisjointQ[train, test] &&
       OrderedQ[train] && OrderedQ[test] && TrueQ[Max[train] < Min[test]] &&
       AllTrue[Join[train, test], IntegerQ[#] && 1 <= # <= n &];
    lastTD = If[Length[train] > 0, rowDate[rows, n, Last[train]], {0, 0, 0}];
    firstTD = If[Length[test] > 0, rowDate[rows, n, First[test]], {0, 0, 0}];
    ok = ok && TrueQ[lastTD[[1]] <= boundary < firstTD[[1]]];
    record["LT-07", ok,
     <|"Boundary" -> If[NumericQ[boundary], boundary, ""],
       "TrainRows" -> Length[train], "TestRows" -> Length[test],
       "LastTrainDate" -> lastTD, "FirstTestDate" -> firstTD|>]];

(* инвариант и каноничность — общий результат для LT-03 и LT-08: f — канонические
   признаки из исходного Raw (одна пересборка); для каждой контрольной строки t —
   одна пересборка из возмущённого Raw и три сравнения: f против f2 по предикторам
   (LT-03), контроль действенности (цель ace обязана измениться), state против f по
   всем ключам строки (LT-08). Контрольные строки: {1, 2, 13, n/4, n/2, 3n/4, n},
   последний train-индекс, первый test-индекс, First[test] - 4 и First[test] + 8;
   только целые в 1..n,
   по одному разу, по возрастанию. При rowsMatch = False или пустом Raw пересборок
   и сравнений нет, RowsTested = {} — Atl`M4`Features на пустом Raw не вызывается *)
invariantCheck[stateRows_, raw_, n_, train_, test_, predictors_] := Module[
    {base = Join[{1, 2, 13, Floor[n/4], Floor[n/2], Floor[3 n/4], n},
       If[ListQ[train] && Length[train] > 0, {Last[train]}, {}],
       If[ListQ[test] && Length[test] > 0,
        {First[test], First[test] - 4, First[test] + 8}, {}]],
     targets, rowsMatch, proceed, f, f2, crow, f2row, srow, keys,
     invMism = 0, canonMism = 0, eff = True},
    targets = validIndices[Union[base], n];
    rowsMatch = Length[raw] === n;
    proceed = rowsMatch && n > 0;
    If[proceed, f = rebuild[raw]; proceed = ListQ[f] && Length[f] === n];
    If[proceed,
     Do[f2 = rebuild[perturb[raw, t]];
       If[ListQ[f2] && Length[f2] === n,
        crow = f[[t]]; f2row = f2[[t]]; srow = stateRows[[t]];
        keys = DeleteDuplicates[Join[predictors, Keys[srow]]];
        (* LT-03: инвариант реализации — возмущение будущего не меняет канонические f *)
        If[Lookup[crow, predictors, Missing["KeyAbsent"]] =!=
           Lookup[f2row, predictors, Missing["KeyAbsent"]], invMism++];
        (* контроль действенности: возмущение обязано менять цель ace *)
        If[Lookup[crow, "ace", Missing["KeyAbsent"]] ===
           Lookup[f2row, "ace", Missing["KeyAbsent"]], eff = False];
        (* LT-08: каноничность — state обязан совпадать с f по всем ключам строки *)
        If[Lookup[srow, keys, Missing["KeyAbsent"]] =!=
           Lookup[crow, keys, Missing["KeyAbsent"]], canonMism++]],
      {t, targets}]];
    <|"RowsTested" -> If[proceed, targets, {}], "ColumnsTested" -> predictors,
      "Mismatches" -> invMism, "CanonMismatches" -> canonMism,
      "Effective" -> If[proceed, eff, False], "RowsMatchRaw" -> rowsMatch|>];

(* RunLT: собирает протокол из восьми проверок; порядок ключей протокола и записей —
   контрактный; предикторы и цели — по фактическим ключам строк (порядок первого
   вхождения); LT-03 и LT-08 — две записи по одному общему результату invariantCheck *)
RunLT[state_Association] := Module[{rows, raw, n, split, allKeys, predictors, tgts, inv},
    rows = Normal[state["Features"]];
    raw = state["Raw"];
    n = Length[rows];
    split = state["Split"];
    allKeys = DeleteDuplicates[Flatten[Keys /@ rows]];
    predictors = Select[allKeys, ! MemberQ[targetKeys, #] &];
    tgts = Select[{"ace", "act"}, MemberQ[allKeys, #] &];
    inv = invariantCheck[rows, raw, n, Lookup[split, "Train", {}],
      Lookup[split, "Test", {}], predictors];
    <|"LT-01" -> lt01[rows, raw, n],
      "LT-02" -> lt02[rows, raw, n],
      "LT-03" -> record["LT-03",
        inv["Mismatches"] === 0 && inv["Effective"] &&
          Length[inv["RowsTested"]] > 0,
        <|"RowsTested" -> inv["RowsTested"], "ColumnsTested" -> inv["ColumnsTested"],
          "Mismatches" -> inv["Mismatches"], "Effective" -> inv["Effective"]|>],
      "LT-04" -> lt04[rows, split, state["NormParams"], state["TestNorm"]],
      "LT-05" -> lt05[state["TSAce"], state["TSHD"]],
      "LT-06" -> lt06[rows, raw, n],
      "LT-07" -> lt07[rows, n, split],
      "LT-08" -> record["LT-08",
        Sort[predictors] === Sort[m5Columns] && inv["RowsMatchRaw"] &&
          inv["Mismatches"] === 0 && inv["CanonMismatches"] === 0 &&
          inv["Effective"] && Length[inv["RowsTested"]] > 0,
        <|"Predictors" -> predictors, "Targets" -> tgts,
          "UnexpectedColumns" -> Select[predictors, ! MemberQ[m5Columns, #] &],
          "RowsMatchRaw" -> inv["RowsMatchRaw"], "RowsTested" -> inv["RowsTested"],
          "Mismatches" -> inv["CanonMismatches"]|>]|>];

ExportLT[lt_, path_] := Export[path, lt, "JSON"];

End[];
EndPackage[];
