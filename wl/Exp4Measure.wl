(* Exp4Measure.wl :: замер времени инференса (L2) и рисунок 4.1.
   Строит состояние сквозного прогона (M2 Load -> M3 Preprocess ->
   M4 Split[1970] -> Features -> Normalize -> M5 RunLT -> M7 Evaluate),
   замеряет пять операций инференса AbsoluteTiming'ом: перед каждым
   замером один пробный вызов (прогрев), затем 20 повторов; в JSON
   пишутся медиана и минимум в миллисекундах. Артефакты:
   wl/out/latency.json (Atl`M8`ExportJSON) и рисунок 4.1 - столбиковая
   диаграмма RMSE пяти моделей по трём окнам walk-forward из блока
   Windows файла wl/out/metrics.json - в sections/figures/
   4.1_rmse_by_window.png (ImageResolution -> 150) и .svg.
   Запуск из корня проекта: python aitool/wl_run.py wl/Exp4Measure.wl --timeout 300

   Лаунчер кодировки: wolframscript -file читает файл в машинной
   кодировке (здесь ISO8859-1, замерено пробником 07.12.2026), поэтому
   кириллица в строковых литералах верхнего уровня искажается. Первое
   выражение перечитывает этот же файл через Get с CharacterEncoding ->
   "UTF-8" и завершает внешний проход Exit[0]; глобальный маркер
   $Exp4UTF8 не даёт внутреннему проходу зациклиться (Perf.wl может
   держать читаемые строки в пакетах M1-M8, этот скрипт - нет).
   Кодировка файла: UTF-8 без BOM, переводы строк LF. *)

If[$Exp4UTF8 =!= True,
  $Exp4UTF8 = True;
  Get[FileNameJoin[{Directory[], "wl", "Exp4Measure.wl"}],
    CharacterEncoding -> "UTF-8"];
  Exit[0]];

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Atl`M1`Init[];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M5Leakage.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M7Evaluate.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M8Report.wl"}], CharacterEncoding -> "UTF-8"];

fail[msg_] := (Print["Ошибка: " <> msg]; Exit[1]);

(* ---- сквозное построение состояния, как в сквозном прогоне ---- *)
csvPath = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
If[! FileExistsQ[csvPath], fail["не найден atlantic_ace.csv в корне проекта"]];
state = Atl`M2`Load[csvPath];
If[state === $Failed, fail["M2 Load"]];
state = Atl`M3`Preprocess[state];
If[state === $Failed, fail["M3 Preprocess"]];
state = Atl`M4`Split[state, 1970];
If[state === $Failed, fail["M4 Split"]];
state = Atl`M4`Features[state];
If[state === $Failed, fail["M4 Features"]];
state = Atl`M4`Normalize[state];
If[state === $Failed, fail["M4 Normalize"]];
lt = Atl`M5`RunLT[state];
If[lt === $Failed, fail["M5 RunLT"]];
(* протокол LT добавляется в state ДО Evaluate - как в Run.wl: иначе
   fail-loud проверка утечки внутри Evaluate не срабатывает, ключ
   "LT" проверяется только при его наличии *)
state = Join[state, <|"LT" -> lt|>];
state = Atl`M7`Evaluate[state];
If[! AssociationQ[state] || ! KeyExistsQ[state, "Models"],
  fail["M7 Evaluate - модели не построены"]];
models = state["Models"];
If[! AllTrue[{"K1", "Predict", "ANN"}, KeyExistsQ[models, #] &],
  fail["в state[\"Models\"] нет K1/Predict/ANN"]];

(* ---- контрольный набор: сырые и нормализованные строки признаков.
   Шкала входа - та же, что при обучении (см. windowMetrics в M7):
   K1 и МНК получают сырые векторы Features, ИНС - TestNorm ---- *)
feat = Atl`M4`FeatureColumns[];
rowsF = Normal[state["Features"]][[state["Split"]["Test"]]];
rowsN = Normal[state["TestNorm"]];
vecsR = N[Lookup[#, feat]] & /@ rowsF;
vecsN = N[Lookup[#, feat]] & /@ rowsN;
If[Length[rowsN] =!= 624, fail["контрольная матрица не 624 строки"]];
vecR1 = First[vecsR];
vecN1 = First[vecsN];

(* ---- замеры: HoldAll, чтобы вызов не вычислялся до AbsoluteTiming ---- *)
repeats = 20;
SetAttributes[measure, HoldAll];
measure[call_] := Module[{times},
   times = Table[First[AbsoluteTiming[call]], {repeats}];
   If[! VectorQ[times, NumericQ], fail["нечисловое время замера"]];
   <|"MedianMS" -> N[1000 Median[times]],
     "MinMS" -> N[1000 Min[times]],
     "Repeats" -> repeats|>];

p = models["Predict"];
ann = models["ANN"];
c1 = models["K1"];

(* МНК: функция принимает список векторов, одна строка - {vecR1} *)
warm = First[p[{vecR1}]];
If[! NumericQ[warm], fail["пробный вызов модели МНК"]];
mPredict = measure[First[p[{vecR1}]]];

warm = ann[vecN1];
If[! NumericQ[warm], fail["пробный одношаговый вызов ИНС"]];
mAnnOne = measure[ann[vecN1]];

warm = ann[vecsN];
If[! VectorQ[warm, NumericQ] || Length[warm] =!= 624,
  fail["пробный батч-вызов ИНС"]];
mAnnBatch = measure[ann[vecsN]];

warm = Atl`M6`ForecastARMA[state];
If[! AssociationQ[warm] || ! KeyExistsQ[warm, "Forecast"],
  fail["пробный вызов ForecastARMA"]];
mArma = measure[Atl`M6`ForecastARMA[state]];

warm = c1[vecR1];
If[warm === $Failed || MissingQ[warm], fail["пробный вызов K1"]];
mK1 = measure[c1[vecR1]];

latency = <|"Model" -> <|
    "Predict.OneStep" -> mPredict,
    "ANN.OneStep" -> mAnnOne,
    "ANN.Batch624" -> mAnnBatch,
    "ARMA.H12" -> mArma,
    "ClassifyK1.OneStep" -> mK1|>,
   "Repeats" -> repeats,
   "Note" -> "Замеры выполнены в разогретом состоянии: перед каждым замером модель вызывалась один раз вне хронометража; приведены медиана и минимум по 20 повторам, время в миллисекундах"|>;
If[! AllTrue[Values[latency["Model"]],
   AssociationQ[#] && NumericQ[#["MedianMS"]] && NumericQ[#["MinMS"]] &],
  fail["нечисловые времена в latency"]];

outDir = FileNameJoin[{Directory[], "wl", "out"}];
If[! DirectoryQ[outDir], CreateDirectory[outDir]];
latPath = FileNameJoin[{outDir, "latency.json"}];
If[Atl`M8`ExportJSON[latency, latPath] === $Failed,
  If[FileExistsQ[latPath], DeleteFile[latPath]];
  fail["ExportJSON не записал latency.json"]];
If[! FileExistsQ[latPath] || ! Positive[FileSize[latPath]],
  fail["latency.json пуст или не записан"]];
checkLat = Quiet@Import[latPath, "RawJSON"];
If[! AssociationQ[checkLat] || ! KeyExistsQ[checkLat, "Model"] ||
   Length[checkLat["Model"]] =!= 5,
  fail["latency.json не читается Import'ом"]];

(* ---- рисунок 4.1: RMSE пяти моделей по трём окнам walk-forward ---- *)
metricsPath = FileNameJoin[{outDir, "metrics.json"}];
If[! FileExistsQ[metricsPath], fail["не найден wl/out/metrics.json"]];
metrics = Quiet@Import[metricsPath, "RawJSON"];
If[! AssociationQ[metrics] || ! KeyExistsQ[metrics, "Windows"],
  fail["metrics.json не содержит блок Windows"]];
winIds = {"1", "2", "3"};
modelKeys = {"Predict", "ANN", "ARMA", "SeasonalNaive", "Climatology"};
rmseData = Table[
   N[Lookup[metrics["Windows", w, "Metrics"], # <> ".RMSE"] & /@ modelKeys],
   {w, winIds}];
If[! MatrixQ[rmseData, NumericQ], fail["RMSE в Windows не числовые"]];
winLabels = Table[
   ToString[metrics["Windows", w, "TrainEnd"] + 1] <> "–" <>
    ToString[metrics["Windows", w, "TestEnd"]], {w, winIds}];

chart = BarChart[rmseData,
   ChartStyle -> {GrayLevel[0.05], GrayLevel[0.25], GrayLevel[0.45],
     GrayLevel[0.65], GrayLevel[0.82]},
   ChartLabels -> {winLabels, None},
   ChartLegends -> {"МНК", "ИНС", "ARMA(2)", "сезонная наивная",
     "климатология"},
   Frame -> True,
   FrameLabel -> {"Окно скользящей проверки", "RMSE, единиц ACE"},
   PlotLabel -> "Средняя квадратическая ошибка моделей по окнам скользящей проверки",
   ImageSize -> 720];

figDir = FileNameJoin[{Directory[], "sections", "figures"}];
If[! DirectoryQ[figDir], CreateDirectory[figDir]];
pngPath = FileNameJoin[{figDir, "4.1_rmse_by_window.png"}];
svgPath = FileNameJoin[{figDir, "4.1_rmse_by_window.svg"}];
If[Export[pngPath, chart, ImageResolution -> 150] === $Failed,
  fail["экспорт PNG"]];
If[Export[svgPath, chart] === $Failed, fail["экспорт SVG"]];
If[! (FileExistsQ[pngPath] && Positive[FileSize[pngPath]] &&
    FileExistsQ[svgPath] && Positive[FileSize[svgPath]]),
  fail["файлы рисунка пусты"]];

Print["Done"];
