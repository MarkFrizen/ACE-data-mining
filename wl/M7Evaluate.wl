(* M7Evaluate.wl :: Atl`M7` — оценка метрик, walk-forward и проверка
   воспроизводимости.
   Evaluate[state] оценивает модели M6 и дополняет state ключами Models
   (обученные объекты нужны модулю M8: confusion-матрицы, график прогноза,
   остатки) и Metrics — плоские числовые ключи: N.Test, K1.*,
   K2.* (для K2 макро-усреднение по классам), Predict.*, ANN.*, ARMA.*
   (на первых 12 test-месяцах), SeasonalNaive*/Climatology* (по всем
   test-строкам и на тех же первых 12 месяцах), плюс Majority.Accuracy,
   ARMA.Model и описательный блок Cluster.* (кривые Penalty/Spread по k
   вставляются как есть из ClusterYears).
   ШКАЛА ВХОДА МОДЕЛЕЙ: признаки, разбиение и
   нормализация перестраиваются по state заново (Split -> Features ->
   Normalize); ClassifyK1, ClassifyK2 и RegressionPredict обучены на
   ненормализованных строках Features (::usage M6: читаются только
   Features и Split), поэтому им подаются сырые test-векторы Features;
   NeuralPredict обучена на TrainNorm, поэтому ей подаются векторы
   TestNorm. Подача всем моделям нормализованных векторов завышала RMSE
   регрессии и вырождала деревья; цели ace и act нормализация не трогает.
   Внутренняя структура: одна приватная windowMetrics[state, lo, hi] —
   окно (lo, hi]: Atl`M4`Split[state, lo] -> Features -> Normalize,
   модели обучаются на train этого состояния, метрики — по test-строкам
   с lo < год <= hi; её вызывают и Evaluate (lo = Split Boundary,
   hi = последний год), и WalkForward (три окна {1970,1988}, {1988,2005},
   {2005,2022}; Mean/SD — по трём окнам для
   каждого числового ключа; Cluster.* в окна не входят).
   Fail-loud: при ключе LT (протокол Atl`M5`RunLT), у которого
   есть запись с Pass =!= True, Evaluate возвращает $Failed с ::leak;
   при $Failed любой функции M6 (включая ClusterYears и MajorityBaseline)
   окно/оценка несостоятельны — возвращается $Failed без Quiet и без
   пропуска окна, сообщения M6 не глушатся.
   MetricsDiff сравнивает структуры метрик рекурсивно по всем
   листьям (приватная leafDiff): числа - модуль машинной разности,
   ассоциации - по совпадающим наборам ключей, списки - по парам
   одинаковой длины, нечисловые листья (строки, булевы, Missing, кривые
   кластеризации) - точным сравнением выражений; MaxAbsDiff - максимум
   по всем листьям (Infinity при структурном или нечисловом расхождении),
   Identical - TrueQ[MaxAbsDiff == 0]; файл metrics.json от Run.wl вложен
   (<|Metrics, Windows, Mean, SD|>), сравнение верхнего уровня было бы
   слепо к значениям: два прогона с разными кривыми кластеризации или
   строкой ARMA.Model давали бы Identical -> True. Сравниваются два
   JSON-файла метрик двух полных прогонов Run.wl в свежих ядрах. Сами файлы
   wl/out/metrics.json и wl/out/repro.json пишет Run.wl, M7
   их не создаёт. Функции M6 вызываются по одному разу на модель без
   кэшей и опций; SeedRandom[Atl`M1`Seed] выполняется внутри M6 и
   ClusterYears, M7 стохастических вызовов не делает.
   Крючок под критерий Фридмана: при DownValues[Atl`Friedman`Test] =!= {}
   в Metrics добавляется ключ Friedman; сам критерий в этой задаче
   не пишется, передается вся ассоциация Metrics (сигнатура будущего
   критерия неизвестна).
   Тексты ::usage и ::message русские; кодировка
   UTF-8 без BOM, переводы строк LF; каждый Get — с CharacterEncoding ->
   "UTF-8". Atl`M7`Evaluate затеняет System`Evaluate (как Atl`M4`
   затеняет System`Split/Normalize): системный Evaluate в коде, загружаемом
   после этого пакета, пишется как System`Evaluate. *)

BeginPackage["Atl`M7`"];

Atl`M7`Evaluate::usage = "Evaluate[state] оценивает модели M6 на состоянии state после M4 и возвращает state с ключами Models и Metrics. Признаки и нормализация перестраиваются по state (Split -> Features -> Normalize): ClassifyK1, ClassifyK2 и RegressionPredict получают сырые векторы Atl`M4`FeatureColumns[] из Features (их шкала обучения), NeuralPredict — нормализованные векторы TestNorm; цели ace и act не нормализуются. Models: K1 — ClassifierFunction, K2 — запись ClassifyK2 целиком (Model, L, ClassCounts, Thresholds — пороги и счетчики нужны M8), Predict — обычная функция МНК (список векторов десяти признаков -> список значений ACE), ANN — NetChain, ARMA — <|Model, AIC, Forecast|>, Baselines — <|SeasonalNaive, Climatology|>, Cluster — результат ClusterYears. Metrics — плоские ключи: N.Test, K1.*, K2.*, Predict.*, ANN.*, ARMA.*, SeasonalNaive*, Climatology*, Majority.Accuracy, ARMA.Model, Cluster.*. $Failed с сообщением Evaluate::leak — если протокол LT содержит запись с Pass =!= True; $Failed (сообщения M6 не глушатся) — если любая функция M6 вернула $Failed.";

Atl`M7`WalkForward::usage = "WalkForward[state] выполняет walk-forward оценку по трём окнам с границами {1970, 1988}, {1988, 2005}, {2005, 2022}: для окна (lo, hi] признаки и нормализация перестраиваются на train с годами <= lo (Atl`M4`Split[state, lo] -> Features -> Normalize), модели M6 обучаются на этом train и получают вход той же шкалы, что при обучении (сырые векторы Features для K1/K2/Predict, нормализованные TestNorm для ANN), метрики считаются по test-строкам с lo < год <= hi. Возвращает ассоциацию Windows (ключи 1, 2, 3; окно — <|TrainEnd, TestEnd, Metrics|>, ключи Metrics — те же плоские, что в Evaluate, кроме Majority и Cluster), Mean и SD — среднее и стандартное отклонение каждого числового ключа по трём окнам. Кластеризация в окна не входит (описательный метод по полной выборке). Если какая-либо функция M6 вернула $Failed, возвращается $Failed без глушения сообщений (fail-loud).";

Atl`M7`MetricsDiff::usage = "MetricsDiff[a, b] рекурсивно сравнивает две структуры метрик (вложенные ассоциации уровня <|Metrics, Windows, Mean, SD|>, списки, числа, строки и булевы значения) и возвращает ассоциацию с ключами Identical и MaxAbsDiff: MaxAbsDiff — машинный вещественный максимум модуля разности по всем числовым листьям (Infinity при несовпадении наборов ключей на любом уровне, длин списков, типов или какого-либо нечислового листа), Identical — TrueQ[MaxAbsDiff == 0].";

Atl`M7`ReproducibilityCheck::usage = "ReproducibilityCheck[path1, path2] читает два JSON-файла метрик (Import[..., \"RawJSON\"] — формат, дающий ассоциации со строковыми ключами) — результаты двух полных прогонов Run.wl в свежих ядрах — сравнивает их через MetricsDiff и возвращает Join[MetricsDiff[...], <|Runs -> 2|>].";

Begin["`Private`"];

Atl`M7`Evaluate::leak = "В протоколе LT состояния есть записи со значением Pass, отличным от True; вычисление метрик остановлено (fail-loud).";

(* Окно (lo, hi]: перестройка признаков и нормализации на train <= lo,
   модели M6 на этом train, метрики по test-строкам с годом <= hi.
   Возвращает <|Metrics -> плоские ключи, Models -> обученные объекты|>;
   Evaluate использует и то и другое, WalkForward - только Metrics.
   Позиции test-строк окна - по годам из Raw (индексы Raw и Features
   совпадают); Baselines считает по всем test-строкам Split, поэтому
   срезается теми же позициями. ШКАЛА ВХОДА: K1/K2/Predict обучены на
   ненормализованных Features - им подаются сырые векторы rowsF/vecsR,
   ANN обучена на TrainNorm - ей vecsN из TestNorm; ace и act в обоих
   наборах строк одинаковы. При $Failed любой модели окно несостоятельно:
   windowMetrics выдает $Failed без Quiet, сообщения M6 не глушатся *)
windowMetrics[state_, lo_, hi_] :=
   Module[{feat, wst, testIdx, years, pos, rowsF, rowsN, vecsR, vecsN,
     labels1, labels2, y, c1, c2, p, ann, arma, bl, models, cm1, cm2,
     pr, an, sn, clim, emP, emA, emAR, emSN, emCL, emSN12, emCL12},
    feat = Atl`M4`FeatureColumns[];
    wst = Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[state, lo]]];
    testIdx = wst["Split"]["Test"];
    years = wst["Raw"][[testIdx, 1, 1]];
    pos = Flatten[Position[years, t_ /; t <= hi]];
    rowsF = Normal[wst["Features"]][[testIdx[[pos]]]];
    rowsN = Normal[wst["TestNorm"]][[pos]];
    (* машинные Real в обоих наборах: NN-порты принимают только Real,
       точные рациональные TestNorm и Features приводятся через N *)
    vecsR = N[Lookup[#, feat]] & /@ rowsF;
    vecsN = N[Lookup[#, feat]] & /@ rowsN;
    labels1 = Lookup[#, "act"] & /@ rowsF;
    y = Lookup[#, "ace"] & /@ rowsF;
    c1 = Atl`M6`ClassifyK1[wst];
    c2 = Atl`M6`ClassifyK2[wst];
    p = Atl`M6`RegressionPredict[wst];
    ann = Atl`M6`NeuralPredict[wst];
    arma = Atl`M6`ForecastARMA[wst];
    bl = Atl`M6`Baselines[wst];
    models = <|"K1" -> c1, "K2" -> c2, "Predict" -> p, "ANN" -> ann,
       "ARMA" -> arma, "Baselines" -> bl|>;
    If[AnyTrue[Values[models], # === $Failed &], Return[$Failed, Module]];
    labels2 = Atl`M6`ActivityClass[#[["ace"]], c2["Thresholds"]] & /@ rowsF;
    cm1 = ClassifierMeasurements[c1, Thread[vecsR -> labels1]];
    cm2 = ClassifierMeasurements[c2["Model"], Thread[vecsR -> labels2]];
    pr = p[vecsR];
    an = ann[vecsN];
    sn = bl["SeasonalNaive"][[pos]];
    clim = bl["Climatology"][[pos]];
    emP = Atl`M6`ErrorMetrics[y, pr];
    emA = Atl`M6`ErrorMetrics[y, an];
    emAR = Atl`M6`ErrorMetrics[y[[;; 12]], arma["Forecast"]];
    emSN = Atl`M6`ErrorMetrics[y, sn];
    emCL = Atl`M6`ErrorMetrics[y, clim];
    emSN12 = Atl`M6`ErrorMetrics[y[[;; 12]], sn[[;; 12]]];
    emCL12 = Atl`M6`ErrorMetrics[y[[;; 12]], clim[[;; 12]]];
    <|"Metrics" -> <|"N.Test" -> Length[pos],
       "K1.Accuracy" -> cm1["Accuracy"],
       (* WL 15.0.1: свойство объекта ClassifierMeasurements и для
          бинарного классификатора дает ассоциацию класс -> значение;
          ключ плоский и числовой - берется
          значение класса 1 (положительный класс) *)
       "K1.Precision" -> If[AssociationQ[#], #[1], #] &[cm1["Precision"]],
       "K1.Recall" -> If[AssociationQ[#], #[1], #] &[cm1["Recall"]],
       "K1.F1Score" -> If[AssociationQ[#], #[1], #] &[cm1["F1Score"]],
       "K1.AccuracyBaseline" -> cm1["AccuracyBaseline"],
       "K2.Accuracy" -> cm2["Accuracy"],
       (* макро-усреднение: у K>2 классов свойство — ассоциация
          класс -> значение, возможно с Indeterminate; среднее по
          значениям без Indeterminate; для бинарного случая — число *)
       "K2.MacroPrecision" ->
        If[AssociationQ[#], Mean[Select[Values[#], # =!= Indeterminate &]],
          N[#]] &[cm2["Precision"]],
       "K2.MacroRecall" ->
        If[AssociationQ[#], Mean[Select[Values[#], # =!= Indeterminate &]],
          N[#]] &[cm2["Recall"]],
       "K2.MacroF1" ->
        If[AssociationQ[#], Mean[Select[Values[#], # =!= Indeterminate &]],
          N[#]] &[cm2["F1Score"]],
       "K2.AccuracyBaseline" -> cm2["AccuracyBaseline"],
       "K2.L" -> c2["L"],
       "Predict.RMSE" -> emP["RMSE"], "Predict.MAE" -> emP["MAE"],
       "ANN.RMSE" -> emA["RMSE"], "ANN.MAE" -> emA["MAE"],
       "ARMA.RMSE" -> emAR["RMSE"], "ARMA.MAE" -> emAR["MAE"],
       "SeasonalNaive.RMSE" -> emSN["RMSE"],
       "SeasonalNaive.MAE" -> emSN["MAE"],
       "Climatology.RMSE" -> emCL["RMSE"],
       "Climatology.MAE" -> emCL["MAE"],
       "SeasonalNaive12.RMSE" -> emSN12["RMSE"],
       "SeasonalNaive12.MAE" -> emSN12["MAE"],
       "Climatology12.RMSE" -> emCL12["RMSE"],
       "Climatology12.MAE" -> emCL12["MAE"]|>,
      "Models" -> models|>];

(* Evaluate: fail-loud по протоколу LT (одна проверка в начале, только
   при наличии ключа LT); окна с lo = Boundary и hi = последний год - на
   реальных данных это все 624 test-строки; при $Failed от windowMetrics,
   ClusterYears или MajorityBaseline оценка несостоятельна - $Failed без
   Part-падения и без глушения сообщений M6 *)
Evaluate[state_Association] :=
   Module[{lo, hi, wm, cl, maj, res},
    If[KeyExistsQ[state, "LT"] &&
      AnyTrue[Values[state["LT"]], #["Pass"] =!= True &],
     Message[Atl`M7`Evaluate::leak]; Return[$Failed, Module]];
    lo = state["Split"]["Boundary"];
    hi = Max[state["Raw"][[All, 1, 1]]];
    wm = windowMetrics[state, lo, hi];
    cl = Atl`M6`ClusterYears[state];
    maj = Atl`M6`MajorityBaseline[state];
    If[wm === $Failed || cl === $Failed || maj === $Failed,
     Return[$Failed, Module]];
    res = Join[state, <|
      "Models" -> Join[wm["Models"], <|"Cluster" -> cl|>],
      "Metrics" -> Join[wm["Metrics"], <|
        "Majority.Accuracy" -> maj["AccuracyTest"],
        "ARMA.Model" -> wm["Models"]["ARMA"]["Model"],
        "Cluster.ElbowK" -> cl["ElbowK"],
        "Cluster.Penalty" -> cl["Penalty"],
        "Cluster.Spread" -> cl["Spread"]|>]|>];
    (* крючок под критерий Фридмана: критерий в этой задаче не
       пишется; при наличии Atl`Friedman`Test передается вся ассоциация
       Metrics - сигнатура будущего критерия неизвестна, угадывать
       скаляры нельзя *)
    If[DownValues[Atl`Friedman`Test] =!= {},
     res["Metrics"]["Friedman"] = Atl`Friedman`Test[res["Metrics"]]];
    res];

(* WalkForward: три окна; Mean/SD по каждому
   числовому ключу окна; при $Failed в любом окне - $Failed целиком *)
WalkForward[state_Association] :=
   Module[{wins = {{1970, 1988}, {1988, 2005}, {2005, 2022}}, ms, keys, k},
    ms = Table[windowMetrics[state, wins[[i, 1]], wins[[i, 2]]], {i, 3}];
    If[AnyTrue[ms, # === $Failed &], Return[$Failed, Module]];
    ms = AssociationThread[Range[3],
      MapThread[<|"TrainEnd" -> #1[[1]], "TestEnd" -> #1[[2]],
         "Metrics" -> #2["Metrics"]|> &, {wins, ms}]];
    keys = Keys[ms[1]["Metrics"]];
    <|"Windows" -> ms,
      "Mean" -> Association@
        Table[k -> Mean[ms[#]["Metrics"][k] & /@ Range[3]], {k, keys}],
      "SD" -> Association@
        Table[k -> StandardDeviation[ms[#]["Metrics"][k] & /@ Range[3]],
         {k, keys}]|>];

(* Рекурсивное сравнение листьев структур метрик: ассоциации - Max по
   листьям при совпадающих наборах ключей, иначе Infinity; списки - Max
   по парам одинаковой длины; числа - модуль машинной разности;
   остальные листья (строки, булевы, Missing, несовпадение типов) -
   точное сравнение выражений. Prepend[..., 0.] страхует Max от пустых
   списков: без него Max[{}] дает -Infinity и тождественные пустые
   структуры получали бы Identical -> False *)
leafDiff[a_, b_] :=
   Which[
    AssociationQ[a] && AssociationQ[b],
     If[Sort[Keys[a]] =!= Sort[Keys[b]], Infinity,
      Max[Prepend[leafDiff[a[#], b[#]] & /@ Keys[a], 0.]]],
    ListQ[a] && ListQ[b],
     If[Length[a] =!= Length[b], Infinity,
      Max[Prepend[MapThread[leafDiff, {a, b}], 0.]]],
    NumericQ[a] && NumericQ[b], Abs[N[a - b]],
    True, If[a === b, 0., Infinity]];

(* Сравнение метрик: MaxAbsDiff - машинный вещественный
   максимум по всем листьям вложенной структуры или Infinity; Identical -
   TrueQ[MaxAbsDiff == 0], значение Infinity естественно дает False *)
MetricsDiff[a_Association, b_Association] :=
   Module[{d = leafDiff[a, b]},
    <|"Identical" -> TrueQ[d == 0], "MaxAbsDiff" -> d|>];

(* Воспроизводимость: два JSON-файла метрик из свежих ядер; файлы пишет
   Run.wl, здесь только чтение и сравнение. Чтение форматом "RawJSON":
   "JSON" в WL 15.0.1 возвращает список правил, RawJSON - ассоциации со
   строковыми ключами, как того требует MetricsDiff *)
ReproducibilityCheck[path1_String, path2_String] :=
   Join[MetricsDiff[Import[path1, "RawJSON"], Import[path2, "RawJSON"]],
     <|"Runs" -> 2|>];

End[];
EndPackage[];
