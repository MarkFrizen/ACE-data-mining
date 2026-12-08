(* M4Split.wl :: Atl`M4` — разбиение по годам, признаки без утечки, нормализация по train.
   Split делит индексы строк state["Raw"] по календарному году (train: год <= boundary,
   test: год > boundary, по умолчанию 1970) и добавляет ключ "Split". Features строит из
   state["Raw"] Dataset с десятью признаками без утечки (лаги x(t-k), окно из прошлого,
   сезонная сумма ACE, точные month_sin/month_cos), столбцом ace и целевым act = Boole[ace > 0]
   и добавляет ключ "Features". Normalize подбирает параметры MinMax/Standardize только по
   не-Missing значениям train и добавляет ключи "NormParams", "TrainNorm", "TestNorm"; Split
   и Features удаляют ключи нормализации, Features сохраняет "Split". *)

BeginPackage["Atl`M4`"];

Atl`M4`Split::usage = "Atl`M4`Split[state, boundary: 1970] разбивает строки state[Raw] по календарному году и возвращает state, дополненный ключом Split -> <|Boundary -> boundary, Train -> trainIdx, Test -> testIdx|> (Train — номера строк с годом <= boundary, Test — с годом > boundary). Ключи NormParams, TrainNorm и TestNorm удаляются. Возвращает $Failed с сообщением Atl`M4`Split::boundary, если граница не удовлетворяет условию первый год <= boundary < последний год. Форма строк не проверяется.";
Atl`M4`Features::usage = "Atl`M4`Features[state] строит десять признаков без утечки будущего только по списку state[Raw] и возвращает state, дополненный ключом Features -> Dataset; строки — ассоциации из 13 ключей в порядке Date, столбцы Atl`M4`FeatureColumns[], ace, act. Ключ Split сохраняется, ключи NormParams, TrainNorm и TestNorm удаляются. Возвращает $Failed с сообщением Atl`M4`Features::unsorted, если даты в Raw не строго возрастают. Форма строк не проверяется; вычисление линейно по числу строк.";
Atl`M4`Normalize::usage = "Atl`M4`Normalize[state, method: MinMax] нормализует столбцы признаков state[Features] параметрами MinMax или Standardize, вычисленными только по не-Missing значениям train (test — параметрами train). Добавляет ключи NormParams, TrainNorm и TestNorm; Missing проходит насквозь, постоянный столбец — в 0. Возвращает $Failed с сообщением Atl`M4`Normalize::method, если method отличен от MinMax и Standardize, и с Atl`M4`Normalize::notrain, если у столбца слишком мало не-Missing train-значений.";
Atl`M4`FeatureColumns::usage = "Atl`M4`FeatureColumns[] возвращает упорядоченный список имён десяти признаковых столбцов — ace_lag1, ace_lag2, ace_lag3, ace_lag12, hd_lag1, hd_lag12, roll_mean_3, cum_season, month_sin, month_cos — контракт столбцов, общий для Dataset Features, тестов и модулей M5/M6. Аргументов не принимает и не завершается ошибкой.";

Begin["`Private`"];

Atl`M4`Split::boundary = "Значение `1` не годится как граница: должно выполняться первый год <= boundary < последний год, иначе train или test оказался бы пустым.";
Atl`M4`Features::unsorted = "Даты в Raw не строго возрастают; для хронологических признаков нужны отсортированные строки.";
Atl`M4`Normalize::method = "Неизвестный метод нормализации `1`; ожидается MinMax или Standardize.";
Atl`M4`Normalize::notrain = "У столбца признака `1` меньше `2` не-Missing значений среди train-строк; MinMax нужно одно, Standardize — два, а lag12 — 13 месяцев train.";

FeatureColumns[] := {"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12",
   "hd_lag1", "hd_lag12", "roll_mean_3", "cum_season", "month_sin", "month_cos"};

(* Split: проверка диапазона года границы; TrueQ превращает невычисленное
   сравнение при нечисловой границе в громкий сбой, а сам диапазон гарантирует
   непустоту обоих списков индексов; форма строк не проверяется *)
Split[state_Association, boundary_:1970] :=
  Module[{raw = Lookup[state, "Raw", {}], years, trainIdx, testIdx},
    If[! TrueQ[raw[[1, 1, 1]] <= boundary < raw[[-1, 1, 1]]],
      Message[Atl`M4`Split::boundary, boundary]; Return[$Failed, Module]];
    years = raw[[All, 1, 1]];
    trainIdx = Flatten[Position[years, y_ /; y <= boundary]];
    testIdx = Flatten[Position[years, y_ /; y > boundary]];
    Join[KeyDrop[state, {"NormParams", "TrainNorm", "TestNorm"}],
      <|"Split" -> <|"Boundary" -> boundary, "Train" -> trainIdx,
         "Test" -> testIdx|>|>]];

(* Features: проверка хронологии, затем столбцы признаков и сборка строк;
   порядок 13 ключей задаётся при сборке; форма строк не проверяется *)
Features[state_Association] :=
  Module[{raw = Lookup[state, "Raw", {}], dates, keys},
    dates = raw[[All, 1]];
    (* даты идут по возрастанию без повторов *)
    If[! (OrderedQ[dates] && DuplicateFreeQ[dates]),
      Message[Atl`M4`Features::unsorted]; Return[$Failed, Module]];
    keys = Join[{"Date"}, FeatureColumns[], {"ace", "act"}];
    Join[KeyDrop[state, {"NormParams", "TrainNorm", "TestNorm"}],
      <|"Features" -> Dataset[AssociationThread[keys, #] & /@ Transpose[{
        dates, lag[raw[[All, 2]], 1], lag[raw[[All, 2]], 2],
        lag[raw[[All, 2]], 3], lag[raw[[All, 2]], 12],
        lag[raw[[All, 3]], 1], lag[raw[[All, 3]], 12],
        rollMean3[raw[[All, 2]]], cumSeason[raw],
        monthSin /@ raw[[All, 1, 2]], monthCos /@ raw[[All, 1, 2]],
        raw[[All, 2]], Boole[# > 0] & /@ raw[[All, 2]]}]]|>]];

(* лаг k: x(t - k); первые k значений серии — Missing *)
lag[v_, k_] := Take[Join[ConstantArray[Missing["NotAvailable"], k], v], Length[v]];

(* среднее трёх предыдущих значений; для t <= 3 — Missing *)
rollMean3[v_] :=
  Table[If[t > 3, Mean[v[[t - 3 ;; t - 1]]], Missing["NotAvailable"]], {t, Length[v]}];

(* накопленный ACE сезона июня–ноября того же года строго до t; для месяцев
   1–6 — точный 0; декабрь (m = 12) в накопитель не попадает *)
cumSeason[raw_] := Module[{s = 0, prevYear = raw[[1, 1, 1]], y, m, val},
   Table[y = raw[[t, 1, 1]]; m = raw[[t, 1, 2]];
     If[y =!= prevYear, s = 0; prevYear = y];
     val = If[m <= 6, 0, s];
     If[6 <= m <= 11, s += raw[[t, 2]]];
     val,
     {t, Length[raw]}]];

(* точные календарные кодировки месяца: январь -> {0, 1}, апрель -> {1, 0} *)
monthSin[m_] := Sin[(2 Pi (m - 1))/12];
monthCos[m_] := Cos[(2 Pi (m - 1))/12];

(* Normalize: проверка метода, затем гарантия покрытия train (Standardize
   требует двух не-Missing значений, MinMax — одного), затем преобразование;
   параметры подбираются только по не-Missing значениям train *)
Normalize[state_Association, method_:"MinMax"] :=
  Module[{rows, feat = FeatureColumns[], tr, te, trainVals, need,
    shortCols, paramsByColumn, transformed},
    If[! MemberQ[{"MinMax", "Standardize"}, method],
      Message[Atl`M4`Normalize::method, method]; Return[$Failed, Module]];
    rows = Normal[state["Features"]];
    tr = state["Split"]["Train"];
    te = state["Split"]["Test"];
    trainVals = AssociationThread[feat,
      Table[Select[rows[[tr, c]], ! MissingQ[#] &], {c, feat}]];
    need = If[method === "Standardize", 2, 1];
    shortCols = Select[feat, Length[trainVals[#]] < need &];
    If[shortCols =!= {},
      Message[Atl`M4`Normalize::notrain, First[shortCols], need];
      Return[$Failed, Module]];
    paramsByColumn = <|Table[
      If[method === "MinMax",
        c -> <|"Min" -> Min[trainVals[c]], "Max" -> Max[trainVals[c]]|>,
        c -> <|"Mean" -> Mean[trainVals[c]], "SD" -> StandardDeviation[trainVals[c]]|>],
      {c, feat}]|>;
    transformed = normalizeRow[#, paramsByColumn, method] & /@ rows;
    Join[state, <|"NormParams" -> <|"Method" -> method,
       "Features" -> paramsByColumn|>,
      "TrainNorm" -> Dataset[transformed[[tr]]],
      "TestNorm" -> Dataset[transformed[[te]]]|>]];

(* одно значение признака, преобразованное параметрами своего столбца *)
transVal[x_, par_Association, "MinMax"] :=
  If[MissingQ[x], x,
    If[par["Max"] == par["Min"], 0, (x - par["Min"])/(par["Max"] - par["Min"])]];
transVal[x_, par_Association, "Standardize"] :=
  If[MissingQ[x], x, If[par["SD"] == 0, 0, (x - par["Mean"])/par["SD"]]];

(* строка с заменёнными десятью значениями признаков; Date, ace и act без изменений *)
normalizeRow[row_, params_, method_] :=
  Join[row, AssociationThread[FeatureColumns[],
    Table[transVal[row[c], params[c], method], {c, FeatureColumns[]}]]];

End[];
EndPackage[];
