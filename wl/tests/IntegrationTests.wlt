(* IntegrationTests.wlt :: интеграционный тест по стадиям.
   Проверяет сквозную цепочку CSV -> M4 -> LT -> M7 на реальных данных
   (без ошибок, все LT Pass, конечные метрики) и артефакты дополнений
   M8 (PerfPlot, PerfTable, ResidualsPlot). Запуск из корня проекта
   (свежее ядро, cwd = корень):
   python aitool/wlt_probe.py wl/tests/IntegrationTests.wlt --timeout 300
   Флаг m11Loaded по DownValues четырех новых символов M8 сохранен как
   защита от вакуумного прохода. Глобальные переменные имеют префикс
   m11*, потому что TestReport исполняет все .wlt в одном ядре; каждый
   тест несет TestID. Правило компактного Actual: вещественные
   сравнения обернуты в TrueQ, вызовы новых функций M8 спрятаны за
   флагом m11Loaded, Actual в любом состоянии - числа/True/False/
   короткие списки, никогда не state, не Dataset и не модель. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M5Leakage.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M7Evaluate.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M8Report.wl"}], CharacterEncoding -> "UTF-8"];

(* Прогрев ML вне тестов - как в wl/tests/M6RegressionTests.wlt: первый
   вызов TimeSeriesModelFit грузит подсистему здесь; Predict/NetTrain
   прогреваются фикстурой m11State (M7 обучает модели внутри) и самими
   тестами M11-03/M11-04, поэтому они не стартуют на холодном ядре *)
TimeSeriesModelFit[TimeSeries[Range[24]], {"AR", 1}];

(* Флаг готовности дополнений M8 - только по DownValues: TestReport при
   чтении файла заранее создает упомянутые в нем символы как пустые, и
   проверка по Names дала бы ложный True *)
m11Loaded = AllTrue[{Atl`M8`ResidualsPlot, Atl`M8`PerfPlot, Atl`M8`PerfTable,
    Atl`M8`PerfMeasure}, DownValues[#] =!= {} &];

(* Фикстуры на реальных данных: цепочка CSV -> M4 (с Normalize, чтобы у
   состояния были TrainNorm/TestNorm для NeuralPredict и M7), протокол LT
   и метрики M7 считаются один раз на файл *)
m11DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m11Base = Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[
    Atl`M3`Preprocess[Atl`M2`Load[m11DataFile]]]]];
m11Lt = Atl`M5`RunLT[m11Base];
m11State = Atl`M7`Evaluate[m11Base];

m11Dir = FileNameJoin[{$TemporaryDirectory, "atl_m11_test"}];
If[! DirectoryQ[m11Dir], CreateDirectory[m11Dir]];

(* Синтетический perf: шесть операций,
   четыре n, время = n^alpha/10^6 с разными alpha; числа положительные,
   чтобы логарифмы и графики строились *)
m11Sizes = {252, 516, 1032, 2064};
m11Slope = <|"load" -> 1.0, "aggregate" -> 1.1, "features" -> 1.2,
    "kmeans" -> 1.3, "classify" -> 1.4, "predict" -> 1.5|>;
m11Perf = <|"Sizes" -> m11Sizes, "Repeats" -> 3,
   "Time" -> AssociationThread[Keys[m11Slope],
     AssociationThread[m11Sizes, N[m11Sizes]^m11Slope[#]/10.^6] & /@ Keys[m11Slope]],
   "Slope" -> m11Slope|>;

(* Реальный хронометраж PerfMeasure на уменьшенном наборе n:
   только за флагом — в RED функции нет, и вызов нарушил
   бы RED-безопасность; один повтор, чтобы преамбула оставалась быстрой. *)
m11PerfReal = If[m11Loaded, Atl`M8`PerfMeasure[{252, 516}, 1],
   Missing["RED"]];

(* M11-01: сквозная цепочка CSV -> M4 дает 2064 месячных строки, из них
   1440 train и 624 test (граница 1970) *)
VerificationTest[
  {Length[m11Base["Raw"]], Length[Normal[m11Base["Features"]]],
   Length[m11Base["Split"]["Train"]], Length[m11Base["Split"]["Test"]]},
  {2064, 2064, 1440, 624},
  TestID -> "M11-01 CSV to features chain"];

(* M11-02: все восемь проверок протокола утечки LT-01...LT-08 (RunLT
   возвращает ассоциацию с ключами "LT-01"..."LT-08", каждая запись -
   ID/Pass/Evidence) обязаны пройти *)
VerificationTest[
  TrueQ[AllTrue[Lookup[Values[m11Lt], "Pass"], # === True &]],
  True,
  TestID -> "M11-02 All leakage tests pass"];

(* M11-03: классификационная стадия - K1 и K2 обучаются на m11Base внутри
   теста; точность на test-строках - числа из [0, 1]; истинные классы K2
   - ActivityClass по порогам модели; векторы признаков - строго Lookup
   по Atl`M4`FeatureColumns[] (row[feat] считает список имен одним
   ключом и дает Missing["KeyAbsent", ...]) *)
VerificationTest[
  Module[{te, feats, c1, c2f, a1, a2},
   te = Normal[m11Base["Features"]][[m11Base["Split"]["Test"]]];
   feats = Lookup[#, Atl`M4`FeatureColumns[]] & /@ te;
   c1 = Atl`M6`ClassifyK1[m11Base];
   c2f = Atl`M6`ClassifyK2[m11Base];
   a1 = ClassifierMeasurements[c1,
      Thread[Rule[feats, te[[All, "act"]]]]]["Accuracy"];
   a2 = ClassifierMeasurements[c2f["Model"],
      Thread[Rule[feats,
        Atl`M6`ActivityClass[#, c2f["Thresholds"]] & /@
         te[[All, "ace"]]]]]["Accuracy"];
   TrueQ /@ {NumericQ[a1], 0 <= a1 <= 1, NumericQ[a2], 0 <= a2 <= 1}],
  ConstantArray[True, 4],
  TestID -> "M11-03 Classification stage finite"];

(* M11-04: регрессионная стадия - четыре прогнозиста обучаются внутри
   теста; входы как в windowMetrics M7: RegressionPredict
   обучена на сырых Features и получает сырые test-векторы,
   NeuralPredict обучена на TrainNorm и получает нормализованные
   test-векторы; ARMA - 12 значений против первых 12 test-значений,
   базлайн - SeasonalNaive на все 624; ErrorMetrics обязана дать
   числовые RMSE и MAE каждому, а RMSE регрессии из теста - совпасть
   с Metrics["Predict.RMSE"] из M7 (детерминированный МНК на тех же
   входах) *)
VerificationTest[
  Module[{rowsF, xF, rowsN, xN, y, pred, ann, ar, bl, mreg, mann, mar,
     mbl},
   rowsF = Normal[m11Base["Features"]][[m11Base["Split"]["Test"]]];
   xF = N[Lookup[#, Atl`M4`FeatureColumns[]]] & /@ rowsF;
   rowsN = Normal[m11Base["TestNorm"]];
   xN = N[Lookup[#, Atl`M4`FeatureColumns[]]] & /@ rowsN;
   y = m11Base["Raw"][[m11Base["Split"]["Test"], 2]];
   pred = Atl`M6`RegressionPredict[m11Base][xF];
   ann = Atl`M6`NeuralPredict[m11Base][xN];
   ar = Atl`M6`ForecastARMA[m11Base]["Forecast"];
   bl = Atl`M6`Baselines[m11Base]["SeasonalNaive"];
   mreg = Atl`M6`ErrorMetrics[y, pred];
   mann = Atl`M6`ErrorMetrics[y, ann];
   mar = Atl`M6`ErrorMetrics[y[[;; Length[ar]]], ar];
   mbl = Atl`M6`ErrorMetrics[y, bl];
   Join[
    TrueQ[NumericQ[#["RMSE"]]] & /@ {mreg, mann, mar, mbl},
    TrueQ[NumericQ[#["MAE"]]] & /@ {mreg, mann, mar, mbl},
    {TrueQ[Abs[mreg["RMSE"] -
        m11State["Metrics"]["Predict.RMSE"]] < 10^-6]}]],
  ConstantArray[True, 9],
  TestID -> "M11-04 Regression stage finite"];

(* M11-05: все числовые значения m11State["Metrics"] конечны. Metrics -
   плоская ассоциация с ключами вида "K1.Accuracy" и "ARMA.Model"
   (::usage Atl`M7`Evaluate); числовая проверка идет по всем ключам,
   кроме строки "ARMA.Model" (проверяется отдельно как строка) и
   описательного блока "Cluster.*" (кривые по k вставлены как есть -
   данные для рисунков M8, а не метрики); >= 25 ключей защищает от
   вакуумного прохода при потере ключей *)
VerificationTest[
  Module[{ms, mkeys, bad},
   ms = m11State["Metrics"];
   mkeys = Select[Keys[ms],
     # != "ARMA.Model" && ! StringContainsQ[#, "Cluster."] &];
   bad = Select[mkeys,
     !(NumericQ[ms[#]] && ! MissingQ[ms[#]] &&
        FreeQ[ms[#], Indeterminate]) &];
   {TrueQ[Length[mkeys] >= 25],
    TrueQ[bad === {}],
    TrueQ[StringQ[ms["ARMA.Model"]]]}],
  {True, True, True},
TestID -> "M11-05 Evaluate metrics are finite numbers"];

(* M11-06: дополнения M8 строят артефакты производительности (таблица
   и рисунок 3.7) и остатков (рисунок 3.8) на синтетическом perf и
   состоянии после M7 - шесть файлов с точными именами; плюс
   PerfMeasure на реальных данных с уменьшенным набором n = {252, 516},
   по одному повтору: шесть операций, целочисленные ключи
   n = Sizes, времена числовые и положительные, наклоны числовые и
   умеренные (Abs < 5), обучение дерева хотя бы на порядок дороже
   МНК-регрессии на обоих n, временных CSV своего
   процесса в $TemporaryDirectory не осталось; старые
   артефакты удаляются перед вызовами (FileExistsQ - по свежим
   файлам), ResidualsPlot зовется на состоянии после M7, CSV 3.7
   проверяется Import'ом на ровно 4 поля в каждой строке (заголовок
   с запятой квотируется). В RED ветка If дает ConstantArray[False, 14] *)
VerificationTest[
  If[! m11Loaded, ConstantArray[False, 14],
   Module[{files, pr, mdTxt, csvFile, csvData, six, keysOk, timesOk, slopesOk,
      clsPred, noTmp, mdOk, csvOk},
    files = FileNameJoin[{m11Dir, #}] & /@ {
       "3.7_perf_time_vs_n.png", "3.7_perf_time_vs_n.svg",
       "3.7_perf.md", "3.7_perf.csv",
       "3.8_residuals_hist.png", "3.8_residuals_hist.svg"};
    Do[If[FileExistsQ[f], DeleteFile[f]], {f, files}];
    Atl`M8`PerfPlot[m11Perf, m11Dir];
    Atl`M8`PerfTable[m11Perf, m11Dir];
    Atl`M8`ResidualsPlot[m11State, m11Dir];
    pr = m11PerfReal;
    six = TrueQ[Length[Keys[pr["Time"]]] === 6];
    keysOk = TrueQ[AllTrue[Values[pr["Time"]],
       Keys[#] === pr["Sizes"] && AllTrue[Keys[#], IntegerQ] &]];
    timesOk = TrueQ[AllTrue[Flatten[Values /@ Values[pr["Time"]]],
       NumericQ[#] && # > 0 &]];
    slopesOk = TrueQ[AllTrue[Values[pr["Slope"]],
       NumericQ[#] && Abs[#] < 5 &]];
    clsPred = TrueQ[
      Min[Values[pr["Time"]["classify"]]] >
       10 Max[Values[pr["Time"]["predict"]]]];
    noTmp = TrueQ[FileNames[
       "atl_perf_" <> ToString[$ProcessID] <> "_*.csv",
       $TemporaryDirectory] === {}];
    mdTxt = ReadString[File[FileNameJoin[{m11Dir, "3.7_perf.md"}]]];
    mdOk = TrueQ[AllTrue[
       DeleteCases[StringSplit[mdTxt, "\r\n" | "\n"], ""],
       StringStartsQ[#, "|"] &]];
    csvFile = FileNameJoin[{m11Dir, "3.7_perf.csv"}];
    csvData = Import[csvFile, "CSV"];
    csvOk = TrueQ[Length[csvData] === 25 &&
       AllTrue[Length /@ csvData, # === 4 &]];
    Join[TrueQ /@ (FileExistsQ /@ files),
     {six, keysOk, timesOk, slopesOk, clsPred, noTmp, mdOk, csvOk}]]],
  ConstantArray[True, 14],
  TestID -> "M11-06 Performance and residual artifacts"];
