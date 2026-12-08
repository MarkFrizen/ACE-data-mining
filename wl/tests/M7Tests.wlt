(* M7Tests.wlt :: тесты модуля Atl`M7` (метрики, walk-forward,
   воспроизводимость). Запуск из корня проекта:
   python aitool/wlt_probe.py wl/tests/M7Tests.wlt --timeout 300 *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M7Evaluate.wl"}], CharacterEncoding -> "UTF-8"];

(* Прогрев TimeSeriesModelFit вне тестов (как в M6RegressionTests.wlt);
   первые вызовы Classify/Predict/NetTrain грузят ML-подсистему в фикстурах
   m7Eval/m7Wf ниже, а не в тестах: каждый тест <= 20 с, все тяжелые
   вычисления - один раз в преамбуле *)
TimeSeriesModelFit[TimeSeries[Range[24]], {"AR", 1}];

(* Флаг готовности - по DownValues, потому что TestReport при чтении файла
   заранее создает символы из его текста как пустые *)
m7Loaded = AllTrue[{Atl`M7`Evaluate, Atl`M7`WalkForward,
    Atl`M7`MetricsDiff, Atl`M7`ReproducibilityCheck},
   DownValues[#] =!= {} &];

(* Фикстуры на реальных данных: состояние, один прогон Evaluate и один
   WalkForward считаются один раз на файл, каждая - под флагом;
   в RED вместо них Missing["RED"] *)
m7DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m7State = If[m7Loaded,
   Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[
      Atl`M3`Preprocess[Atl`M2`Load[m7DataFile]]]]],
   Missing["RED"]];
m7Base = If[m7Loaded, Atl`M6`Baselines[m7State], Missing["RED"]];
m7Eval = If[m7Loaded, Atl`M7`Evaluate[m7State], Missing["RED"]];
m7Wf = If[m7Loaded, Atl`M7`WalkForward[m7State], Missing["RED"]];

(* Первые 12 test-строк: индексы, фактические ace (Raw, единицы ACE) и
   сезонно-наивные прогнозы Baselines - для прямого пересчета 12-месячной
   метрики в M7-03 *)
m7Idx12 = If[m7Loaded, m7State["Split"]["Test"][[;; 12]], {}];
m7Y12 = If[m7Loaded, m7State["Raw"][[m7Idx12, 2]], {}];
m7Sn12 = If[m7Loaded, m7Base["SeasonalNaive"][[;; 12]], {}];

(* Независимый эталон M7-03: независимо переобученные модель K1 и
   регрессия Predict на том же state (обе детерминированы при
   фиксированном seed) и сырые test-векторы/метки из Features - K1, K2
   и Predict обучены на ненормализованных признаках, поэтому вход их
   применения - Features, а не TestNorm; ace и act оттуда же *)
m7TestIdx = If[m7Loaded, m7State["Split"]["Test"], {}];
m7Y = If[m7Loaded, m7State["Raw"][[m7TestIdx, 2]], {}];
m7Act = If[m7Loaded,
   Lookup[#, "act"] & /@ Normal[m7State["Features"]][[m7TestIdx]], {}];
m7XsRaw = If[m7Loaded,
   N[Lookup[#, Atl`M4`FeatureColumns[]]] & /@
     Normal[m7State["Features"]][[m7TestIdx]], {}];
m7Pred = If[m7Loaded, Atl`M6`RegressionPredict[m7State], Missing["RED"]];
m7C1 = If[m7Loaded, Atl`M6`ClassifyK1[m7State], Missing["RED"]];

(* Числовые ключи метрик Evaluate (включая Majority.Accuracy и
   Cluster.ElbowK) и список ключей без числовой проверки: ARMA.Model -
   строка, Cluster.Penalty и Cluster.Spread - кривые по k из ClusterYears
   (ассоциации), поэтому для них только KeyExistsQ *)
m7NumKeys = {"N.Test", "K1.Accuracy", "K1.Precision", "K1.Recall",
   "K1.F1Score", "K1.AccuracyBaseline", "K2.Accuracy", "K2.MacroPrecision",
   "K2.MacroRecall", "K2.MacroF1", "K2.AccuracyBaseline", "K2.L",
   "Predict.RMSE", "Predict.MAE", "ANN.RMSE", "ANN.MAE", "ARMA.RMSE",
   "ARMA.MAE", "SeasonalNaive.RMSE", "SeasonalNaive.MAE", "Climatology.RMSE",
   "Climatology.MAE", "SeasonalNaive12.RMSE", "SeasonalNaive12.MAE",
   "Climatology12.RMSE", "Climatology12.MAE", "Majority.Accuracy",
   "Cluster.ElbowK"};
m7AllKeys = Join[m7NumKeys, {"ARMA.Model", "Cluster.Penalty",
    "Cluster.Spread"}];
m7WfKeys = {"K1.Accuracy", "K2.MacroF1", "Predict.RMSE", "ANN.RMSE",
   "ARMA.RMSE", "SeasonalNaive.RMSE", "Climatology.RMSE"};

(* M7-01: в Metrics из Evaluate присутствуют все ключи метрик (кроме
   Friedman), числовые ключи - числа, N.Test = 624; в RED ветка If дает False *)
VerificationTest[
  If[! m7Loaded, False,
   Module[{m = m7Eval["Metrics"]},
     TrueQ[AllTrue[m7AllKeys, KeyExistsQ[m, #] &] &&
       AllTrue[m7NumKeys, NumericQ[Lookup[m, #]] &] &&
       m["N.Test"] === 624]]],
  True,
  TestID -> "M7-01 Evaluate has all metric keys"];

(* M7-02: и точность, и базовая точность, и мажоритарная модель на месте;
   кто больше - сознательно не проверяется (сравнение с базой - предмет
   анализа, не теста) *)
VerificationTest[
  If[! m7Loaded, False,
   Module[{m = m7Eval["Metrics"]},
     TrueQ[KeyExistsQ[m, "K1.Accuracy"] &&
       KeyExistsQ[m, "K1.AccuracyBaseline"] &&
       KeyExistsQ[m, "Majority.Accuracy"] && 0 <= m["K1.Accuracy"] <= 1]]],
  True,
  TestID -> "M7-02 Classification beats baseline is reported, not assumed"];

(* M7-03: RMSE всех регрессий и базовых моделей положительны; 12-месячная
   метрика SeasonalNaive12 совпадает ТОЧНО (===) с прямым расчетом
   ErrorMetrics на тех же входах (обе стороны считает одна функция);
   Predict.RMSE и K1.Accuracy совпадают точно с независимо переобученными
   m7Pred и m7C1 на сырых векторах Features - при расчете метрик на
   чужой шкале (TestNorm) тождество нарушается *)
VerificationTest[
  If[! m7Loaded, False,
   Module[{m = m7Eval["Metrics"]},
     TrueQ[m["Predict.RMSE"] > 0 && m["SeasonalNaive.RMSE"] > 0 &&
       m["Climatology.RMSE"] > 0 && m["ARMA.RMSE"] > 0 &&
       m["SeasonalNaive12.MAE"] ===
        Atl`M6`ErrorMetrics[m7Y12, m7Sn12]["MAE"] &&
       m["Predict.RMSE"] ===
        Atl`M6`ErrorMetrics[m7Y, m7Pred[m7XsRaw]]["RMSE"] &&
       m["K1.Accuracy"] ===
        ClassifierMeasurements[m7C1, Thread[m7XsRaw -> m7Act]]["Accuracy"]]]],
  True,
  TestID -> "M7-03 Regression metrics compared with baselines"];

(* M7-04: ровно три окна {1970,1988}, {1988,2005}, {2005,2022}; в каждом
   ключевые метрики на месте и числовые; размеры test-блоков 216/204/204 *)
VerificationTest[
  If[! m7Loaded, False,
   Module[{w = m7Wf["Windows"]},
     TrueQ[Length[w] === 3 &&
       Values[w[[All, "TestEnd"]]] === {1988, 2005, 2022} &&
       Values[w[[All, "TrainEnd"]]] === {1970, 1988, 2005} &&
       Values[#["Metrics"]["N.Test"] & /@ w] === {216, 204, 204} &&
       AllTrue[Values[w],
        Function[wm, AllTrue[m7WfKeys,
          NumericQ[Lookup[wm["Metrics"], #]] &]]]]]],
  True,
  TestID -> "M7-04 Walk-forward three windows"];

(* M7-05: агрегат Mean и разброс SD по одному и тому же набору ключей;
   Mean/SD по Predict.RMSE совпадают с прямым расчетом по трем окнам
   (точность 10^-12) *)
VerificationTest[
  If[! m7Loaded, False,
   Module[{m = m7Wf["Mean"], sd = m7Wf["SD"], vals},
     vals = Values[#["Metrics"]["Predict.RMSE"] & /@ m7Wf["Windows"]];
     TrueQ[Length[m] >= 16 && Sort[Keys[m]] === Sort[Keys[sd]] &&
       Abs[m["Predict.RMSE"] - Mean[vals]] <= 10^-12 &&
       Abs[sd["Predict.RMSE"] - StandardDeviation[vals]] <= 10^-12]]],
  True,
  TestID -> "M7-05 Walk-forward aggregate mean and spread"];

(* M7-06: MetricsDiff на синтетике, без флага - рекурсивное сравнение по
   всем листьям вложенной структуры (файл metrics.json от Run.wl вложен,
   сравнение верхнего уровня было бы слепо к значениям): (1) одинаковые
   вложенные ассоциации, (2) отличие 0.5 в числе внутри вложенной
   ассоциации, (3) разные наборы ключей на вложенном уровне, (4) отличная
   строка ARMA.Model; MaxAbsDiff - машинный вещественный или Infinity,
   в RED MetricsDiff не вычисляется, TrueQ дает False *)
VerificationTest[
  Module[{d = <|"Metrics" -> <|"A" -> 1.0, "B" -> <|"C" -> 2|>|>,
      "Model" -> "AR(2)"|>,
     e = <|"Metrics" -> <|"A" -> 1.0, "B" -> <|"C" -> 2.5|>|>,
      "Model" -> "AR(2)"|>,
     f = <|"Metrics" -> <|"A" -> 1.0, "B" -> <|"C" -> 2, "D" -> 3|>|>,
      "Model" -> "AR(2)"|>,
     g = <|"Metrics" -> <|"A" -> 1.0, "B" -> <|"C" -> 2|>|>,
      "Model" -> "MA(1)"|>, d1, d2, d3, d4},
    d1 = Atl`M7`MetricsDiff[d, d];
    d2 = Atl`M7`MetricsDiff[d, e];
    d3 = Atl`M7`MetricsDiff[d, f];
    d4 = Atl`M7`MetricsDiff[d, g];
    TrueQ[d1["Identical"] === True && TrueQ[d1["MaxAbsDiff"] == 0] &&
      d2["Identical"] === False && TrueQ[d2["MaxAbsDiff"] == 0.5] &&
      d3["Identical"] === False && d3["MaxAbsDiff"] === Infinity &&
      d4["Identical"] === False && d4["MaxAbsDiff"] === Infinity]],
  True,
  TestID -> "M7-06 MetricsDiff"];

(* M7-07: крючок под критерий Фридмана - ключ Friedman есть ровно тогда, когда определен
   Atl`Friedman`Test; под флагом, как остальные тесты на Evaluate: в RED
   KeyExistsQ на Missing["RED"] дает сообщение и вакуумный MessagesFailure *)
VerificationTest[
  If[! m7Loaded, False,
   KeyExistsQ[m7Eval, "Friedman"] === (DownValues[Atl`Friedman`Test] =!= {})],
  True,
  TestID -> "M7-07 Friedman hook absent"];

(* M7-08: fail-loud - протокол LT с записью Pass -> False
   (формат записи wl/M5Leakage.wl) дает $Failed и сообщение ::leak;
   синтетика, без реальных моделей, но за флагом *)
VerificationTest[
  If[! m7Loaded, False,
   Atl`M7`Evaluate[<|"LT" -> <|"LT-01" -> <|"ID" -> "LT-01",
       "Pass" -> False, "Evidence" -> <|"Mismatches" -> 1|>|>|>|>]],
  $Failed,
  {Atl`M7`Evaluate::leak},
  TestID -> "M7-08 LT fail-loud"];

(* Фикстуры M7-09: два синтетических JSON-файла метрик во временном
   каталоге (в wl/tests и wl/out ничего не пишется); структура вложена,
   как metrics.json от Run.wl; во втором файле A отличается на 0.5.
   Ключи только строковые - JSON не допускает нестроковых *)
m7vJ1 = <|"Metrics" -> <|"A" -> 1.5, "B" -> <|"C" -> 2|>|>,
    "Windows" -> <|"W1" -> <|"RMSE" -> 10.5|>|>|>;
m7vJ2 = <|"Metrics" -> <|"A" -> 2.0, "B" -> <|"C" -> 2|>|>,
    "Windows" -> <|"W1" -> <|"RMSE" -> 10.5|>|>|>;
m7vF1 = If[m7Loaded,
   FileNameJoin[{$TemporaryDirectory, "m7_repro_a.json"}], ""];
m7vF2 = If[m7Loaded,
   FileNameJoin[{$TemporaryDirectory, "m7_repro_b.json"}], ""];
m7vExp = If[m7Loaded,
   Export[m7vF1, m7vJ1, "JSON"] =!= $Failed &&
     Export[m7vF2, m7vJ2, "JSON"] =!= $Failed, False];

(* M7-09: ReproducibilityCheck на файлах - чтение RawJSON дает
   ассоциации, рекурсивное сравнение ловит 0.5 внутри вложенной
   структуры; файл, сравненный с самим собой, дает Identical и ноль *)
VerificationTest[
  If[! m7Loaded || ! m7vExp, False,
   Module[{same, diff},
     same = Atl`M7`ReproducibilityCheck[m7vF1, m7vF1];
     diff = Atl`M7`ReproducibilityCheck[m7vF1, m7vF2];
     TrueQ[same["Identical"] === True && TrueQ[same["MaxAbsDiff"] == 0] &&
       diff["Identical"] === False && TrueQ[diff["MaxAbsDiff"] == 0.5]]]],
  True,
  TestID -> "M7-09 ReproducibilityCheck on files"];
