(* M6Models.wl :: Atl`M6` - модели раздела 3: классификация активности
   (K1 - бинарное решающее дерево по act; K2 - многоуровневое дерево по
   квантильным порогам ace с гардом: не менее 30 train-строк на класс,
   откат на L = 2; MajorityBaseline - мажоритарный базлайн; ActivityClass -
   уровни ace) и части Tasks 7-8 (регрессия, прогноз, кластеризация).
   Признаки классификаций - все столбцы первой train-строки, кроме Date, ace, act и hd;
   обучаются только полные train-строки; перед Classify - SeedRandom[Atl`M1`Seed], поэтому
   Atl`M1` должен быть загружен раньше. Get файла - с CharacterEncoding -> "UTF-8". *)

BeginPackage["Atl`M6`"];

Atl`M6`ClassifyK1::usage = "ClassifyK1[state] строит бинарный классификатор активности по столбцу act и возвращает ClassifierFunction. Признаки - все столбцы первой train-строки, кроме Date, ace, act и hd, в порядке следования; обучаются только полные train-строки без Missing в признаках, test-строки не читает. Перед обучением SeedRandom[Atl`M1`Seed], обучение - Classify с Method -> \"DecisionTree\" и FeatureNames -> имена признаков. Корректность state не проверяется.";
Atl`M6`ClassifyK2::usage = "ClassifyK2[state], ClassifyK2[state, L] строит многоуровневый классификатор по ace; L - целое не меньше 2, по умолчанию 3; иначе $Failed с ClassifyK2::level. Уровни - квантильные пороги ненулевых train-ace: Quantile[nz, Range[1, L - 1]/L]. Результат - ассоциация Model, L, ClassCounts (Train и Test: счетчики классов 0..L по всем строкам), Thresholds. Гард: класс 0..L - не менее 30 train-строк; при отказе уровни снижаются до 2, при повторном - $Failed с ClassifyK2::guard.";
Atl`M6`ActivityClass::usage = "ActivityClass[ace, thresholds] возвращает номер уровня активности: 0 для ace <= 0 (неактивный месяц), иначе 1 + число порогов t из thresholds, для которых t <= ace; значение, равное порогу, относится к верхнему уровню, всего уровней Length[thresholds] + 1.";
Atl`M6`MajorityBaseline::usage = "MajorityBaseline[state] возвращает ассоциацию с ключами Class (мажоритарный класс столбца act по train-строкам, первый из Commonest при равенстве), AccuracyTrain, AccuracyTest и AccuracyFull - точные рациональные доли этого класса среди train-строк, test-строк и их объединения. Признаки состояния не используются, читаются только ключи Features и Split.";

Atl`M6`RegressionPredict::usage = "RegressionPredict[state] строит одношаговую регрессию ACE по десяти безутечочным признакам Atl`M4`FeatureColumns[] (значения признаков не позднее t-1) методом наименьших квадратов (LeastSquares) со свободным членом и возвращает обычную функцию. Predict не используется, потому что его автоматический выбор метода и численный путь невоспроизводимы между вызовами (измерено 03-04.12.2026). Читаются только ключи Features и Split состояния; обучаются только полные train-строки без Missing в признаках (нормализация признаков не требуется), цель - столбец ace как машинные Real. Форма для вызова: вход - список векторов из десяти чисел в порядке FeatureColumns[] (те же признаки, что при обучении), выход - список из стольких же предсказанных значений ACE.";
Atl`M6`NeuralPredict::usage = "NeuralPredict[state] строит нейросетевую регрессию ACE: NetChain из LinearLayer[16], Ramp и LinearLayer[1] с ReshapeLayer[{}] (вектор длины 1 превращается в число; потеря по умолчанию - средний квадрат ошибки), вход - 10 нормализованных признаков. Читается ключ TrainNorm состояния; обучаются только полные train-строки без Missing в признаках, test при обучении не используется. Цель ace стандартизуется по train (среднее mu, стандартное отклонение sd): сеть учится предсказывать стандартизованный ace (NetTrain с MaxTrainingRounds -> 200 и BatchSize -> 64, без ValidationSet, перед началом SeedRandom[Atl`M1`Seed]); после обучения к сети добавляется ElementwiseLayer[(# sd + mu) &], поэтому model[featureVectors] сразу возвращает значения в единицах ACE. Форма для вызова: вход - список векторов из десяти машинных чисел (Real; точные рациональные нужно привести через N, иначе NetChain::invindata2), выход - плоский список из стольких же чисел. Возвращает NetChain.";
Atl`M6`ForecastARMA::usage = "ForecastARMA[state] и ForecastARMA[state, h] (h - горизонт в месяцах, по умолчанию 12) подбирает модель временного ряда на train-значениях ACE в индексной шкале (TimeSeries[values], равномерные отсчёты) и возвращает ассоциацию с ключами Model (имя вида \"AR(1)\", \"ARMA(1,1)\"), AIC (AIC выбранной модели) и Forecast (список из h значений TimeSeriesForecast для первых h месяцев test). Кандидаты: AR(1), AR(2), MA(1), MA(2), ARMA(1,1) (TimeSeriesModelFit с {\"AR\", 1}, {\"AR\", 2}, {\"MA\", 1}, {\"MA\", 2}, {\"ARMA\", {1, 1}}); выбирается модель с минимальным model[\"AIC\"]. Читаются только ключи Raw и Split состояния.";
Atl`M6`Baselines::usage = "Baselines[state] возвращает ассоциацию с ключами SeasonalNaive и Climatology - базовые прогнозы ACE длины Length[state[Split][Test]] в порядке test-строк. SeasonalNaive(t) = наблюдённый ACE месяца t-12; Climatology(t) = средний ACE календарного месяца строки t по train-строкам. Читаются только ключи Raw и Split состояния.";
Atl`M6`ErrorMetrics::usage = "ErrorMetrics[yTrue, yPred] возвращает ассоциацию с ключами RMSE (Sqrt[Mean[(yTrue - yPred)^2]]), MAE (Mean[Abs[yTrue - yPred]]) и n (Length[yTrue]) - метрики качества регрессии; MAPE не считается, так как в данных есть нули.";
Atl`M6`ClusterYears::usage = "ClusterYears[state], ClusterYears[state, kRange] и ClusterYears[state, kRange, nRuns] (kRange - список чисел кластеров, по умолчанию Range[2, 8]; nRuns - число прогонов серии, по умолчанию 5) выполняет описательную кластеризацию лет методом k-средних и возвращает ассоциацию с ключами Penalty (для каждого k - ассоциация Mean и SD: среднее и стандартное отклонение функции штрафа по nRuns прогонам; штраф - сумма по кластерам квадратов расстояний строк-годов до центра кластера), ElbowK (число кластеров по методу локтя: k с наибольшим расстоянием от точки (k, Mean) до хорды, соединяющей крайние точки (kmin, Mean[kmin]) и (kmax, Mean[kmax])), Clusters (для каждого k - метки кластеров первого прогона серии, по одной на год) и Spread (для каждого k - средний Жаккар разбиений по парам прогонов серии: доля пар лет, со-кластерных в обоих разбиениях, среди пар, со-кластерных хотя бы в одном). Матрица строится только из ключа Raw состояния: строка года - 12 месячных значений ACE, годы в порядке следования; нормализация не выполняется (описательный метод, значения в одних единицах). Прогон j выполняется с RandomSeeding -> 20261129 + j, j = 0 .. nRuns - 1; кластеризация строк-годов выполняется FindClusters с Method -> \"KMeans\" и DistanceFunction -> SquaredEuclideanDistance; метка года - номер кластера. При nRuns = 1 (единственный прогон) SD равна 0, а Spread отсутствует (Missing[\"NotAvailable\"]).";

Begin["`Private`"];

(* Сообщения K2: проверка L и гард уровней *)
Atl`M6`ClassifyK2::level = "Число уровней L должно быть целым и не меньше 2, получено `1`.";
Atl`M6`ClassifyK2::guard = "Даже при L = 2 минимальная численность класса среди train-строк равна `1` (требуется не менее 30); модель K2 не построена.";

(* Имена признаков: ключи строки минус Date, ace, act и hd, в порядке
   следования; hd - одновременный HD(t), запрещенный как предиктор,
   в deny-list на случай состояния с таким столбцом *)
featureNames[row_Association] :=
  Select[Keys[row], ! MemberQ[{"Date", "ace", "act", "hd"}, #] &];

(* Полная строка: все значения признаков не Missing *)
completeRowQ[row_, feat_] := AllTrue[Lookup[row, feat], ! MissingQ[#] &];

(* Полные строки: применяются к train-строкам *)
completeRows[rows_, feat_] := Select[rows, completeRowQ[#, feat] &];

(* Обучающий набор: вектор признаков -> класс; векторы строго Lookup,
   потому что row[feat] считает список имен одним ключом *)
trainingSet[rows_, feat_, classFn_] := (Lookup[#, feat] -> classFn[#]) & /@ rows;

(* Обучение: фиксированный seed из M1, решающее дерево, имена признаков *)
trainTree[tset_, feat_] := (SeedRandom[Atl`M1`Seed];
  Classify[tset, Method -> "DecisionTree", FeatureNames -> feat]);

(* Счетчики классов 0..L по ВСЕМ train- и test-строкам, нули включены;
   test-счетчики справочные: на гард и выбор L они не влияют *)
classCounts[tr_, te_, cuts_, l_] :=
  Module[{clsTr = ActivityClass[#, cuts] & /@ tr[[All, "ace"]],
    clsTe = ActivityClass[#, cuts] & /@ te[[All, "ace"]]},
   <|"Train" -> Association@Table[k -> Count[clsTr, k], {k, 0, l}],
     "Test" -> Association@Table[k -> Count[clsTe, k], {k, 0, l}]|>];

(* Гард уровней по TRAIN: каждый класс не реже 30 train-строк; тестовые
   счетчики ClassCounts приводятся справочно и на выбор L не влияют *)
guardOk[counts_] := AllTrue[Values[counts["Train"]], # >= 30 &];

(* Уровень активности: 0 для ace <= 0, иначе 1 + число порогов <= ace;
   значение, равное порогу, уходит в верхний уровень *)
ActivityClass[ace_, thresholds_List] :=
  If[ace > 0, 1 + Count[thresholds, t_ /; t <= ace], 0];

(* K1: бинарное решающее дерево по столбцу act полных train-строк *)
ClassifyK1[state_] :=
  Module[{rows, sp, feat, comp},
    rows = Normal[state["Features"]]; sp = state["Split"];
    feat = featureNames[rows[[sp["Train"]]][[1]]];
    comp = completeRows[rows[[sp["Train"]]], feat];
    trainTree[trainingSet[comp, feat, #[["act"]] &], feat]];

(* K2: многоуровневое дерево по квантильным порогам ace; проверка L,
   пороги и счетчики, гард с откатом на L = 2, обучение на полных
   train-строках *)
ClassifyK2[state_, lev_:3] :=
  Module[{rows, sp, feat, tr, te, nz, comp, luse, cuts, counts},
    rows = Normal[state["Features"]]; sp = state["Split"];
    feat = featureNames[rows[[sp["Train"]]][[1]]];
    tr = rows[[sp["Train"]]]; te = rows[[sp["Test"]]];
    If[! (IntegerQ[lev] && lev >= 2),
      Message[Atl`M6`ClassifyK2::level, lev]; Return[$Failed, Module]];
    nz = Select[tr[[All, "ace"]], # > 0 &];
    comp = completeRows[tr, feat];
    luse = lev; cuts = Quantile[nz, Range[1, luse - 1]/luse];
    counts = classCounts[tr, te, cuts, luse];
    If[! guardOk[counts], luse = 2; cuts = Quantile[nz, {1/2}];
      counts = classCounts[tr, te, cuts, luse];
      If[! guardOk[counts],
        Message[Atl`M6`ClassifyK2::guard, Min[Values[counts["Train"]]]];
        Return[$Failed, Module]]];
    <|"Model" ->
      trainTree[trainingSet[comp, feat, ActivityClass[#[["ace"]], cuts] &],
        feat], "L" -> luse, "ClassCounts" -> counts, "Thresholds" -> cuts|>];

(* Мажоритарный базлайн: класс act из Commonest по train, доли точные *)
MajorityBaseline[state_] :=
  Module[{rows, sp, atr, ate, all, cls},
    rows = Normal[state["Features"]]; sp = state["Split"];
    atr = rows[[sp["Train"]]][[All, "act"]];
    ate = rows[[sp["Test"]]][[All, "act"]];
    all = Join[atr, ate];
    cls = First[Commonest[atr]];
    <|"Class" -> cls, "AccuracyTrain" -> Count[atr, cls]/Length[atr],
      "AccuracyTest" -> Count[ate, cls]/Length[ate],
      "AccuracyFull" -> Count[all, cls]/Length[all]|>];

(* ===== Регрессия ACE, ИНС, прогноз ARMA, базовые модели и
   метрики качества.
   Оба предиктора принимают на вход векторы десяти признаков в порядке
   Atl`M4`FeatureColumns[]; одновременный HD(t) предиктором не является -
   из hd входят только лаги hd_lag1/hd_lag12. Стохастическая процедура в
   модуле одна - NetTrain в NeuralPredict, перед ней выполняется
   SeedRandom[Atl`M1`Seed]. Защита от некорректного ввода не ставится:
   достаточно штатных сообщений WL. ===== *)

(* Регрессия: метод наименьших квадратов со свободным членом на тех же
   данных, что и другие модели M6 - ключи Features и Split, полные
   train-строки без Missing в признаках, цель ace как машинные Real.
   Predict не используется: его автоматический выбор метода и численный
   путь невоспроизводимы между вызовами *)
RegressionPredict[state_] :=
  Module[{feat, rows, tr, comp, beta},
    feat = Atl`M4`FeatureColumns[];
    rows = Normal[state["Features"]];
    tr = state["Split"]["Train"];
    comp = Select[rows[[tr]], AllTrue[Lookup[#, feat], Not@*MissingQ] &];
    beta = LeastSquares[
      Append[N[Lookup[#, feat]], 1] & /@ comp,
      N[comp[[All, "ace"]]]];
    Function[v, (Append[N[#], 1] & /@ v) . beta]];

(* ИНС: ключ TrainNorm (нормализованные признаки); цель ace
   стандартизуется по train (mu, sd), после обучения NetAppend добавляет
   выходной слой обратной стандартизации; test не участвует. Скалярный
   выход: ReshapeLayer[{}] превращает вектор длины 1 от LinearLayer[1]
   в число (декодер NetDecoder["Scalar"] устарел в WL 15.0.1),
   поэтому model[featureVectors] возвращает
   плоский список чисел в единицах ACE *)
NeuralPredict[state_] :=
  Module[{feat, rows, comp, xs, ace, mu, sd, zs, net},
    feat = Atl`M4`FeatureColumns[];
    rows = Normal[state["TrainNorm"]];
    comp = Select[rows, AllTrue[Lookup[#, feat], Not@*MissingQ] &];
    (* машинные числа: NN-порты принимают только Real, а TrainNorm
       содержит точные рациональные (например month_sin для месяцев) *)
    xs = N[Lookup[#, feat]] & /@ comp;
    ace = N[comp[[All, "ace"]]];
    mu = Mean[ace];
    sd = StandardDeviation[ace];
    zs = (ace - mu)/sd;
    SeedRandom[Atl`M1`Seed];
    net = NetTrain[
      NetAppend[
       NetChain[{LinearLayer[16], Ramp, LinearLayer[1]}, "Input" -> 10],
       ReshapeLayer[{}]],
      Thread[xs -> zs], MaxTrainingRounds -> 200, BatchSize -> 64,
      TrainingProgressReporting -> None];
    NetAppend[net, ElementwiseLayer[(# sd + mu) &]]];

(* Прогноз ARMA: train-ACE в индексной шкале (календарные даты дают
   TemporalData::rsmplng), пять кандидатов, минимум AIC штатного доступа
   model["AIC"]; прогноз - таблица скаляров TimeSeriesForecast на каждый
   шаг 1..h *)
ForecastARMA[state_, h_:12] :=
  Module[{raw, tr, vals, ts, names, tspecs, fits, aics, k, fc},
    raw = state["Raw"];
    tr = state["Split"]["Train"];
    vals = raw[[tr, 2]];
    ts = TimeSeries[vals];
    names = {"AR(1)", "AR(2)", "MA(1)", "MA(2)", "ARMA(1,1)"};
    tspecs = {{"AR", 1}, {"AR", 2}, {"MA", 1}, {"MA", 2}, {"ARMA", {1, 1}}};
    fits = Table[TimeSeriesModelFit[ts, tspecs[[j]]], {j, 5}];
    aics = #["AIC"] & /@ fits;
    k = Ordering[aics, 1][[1]];
    fc = Table[TimeSeriesForecast[fits[[k]], j], {j, h}];
    <|"Model" -> names[[k]], "AIC" -> aics[[k]], "Forecast" -> fc|>];

(* Базовые модели: сезонная наивная (ACE месяца t-12) и климатологическая
   (средний ACE календарного месяца по train); нужны только Raw и Split *)
Baselines[state_] :=
  Module[{raw, tr, te, vals, months, clim},
    raw = state["Raw"];
    tr = state["Split"]["Train"];
    te = state["Split"]["Test"];
    vals = raw[[All, 2]];
    months = raw[[All, 1, 2]];
    clim = Table[Mean@Pick[vals[[tr]], months[[tr]], m], {m, 12}];
    <|"SeasonalNaive" -> vals[[te - 12]],
      "Climatology" -> clim[[months[[te]]]]|>];

(* Метрики регрессии: RMSE, MAE и число точек; MAPE не считается *)
ErrorMetrics[yTrue_, yPred_] :=
  <|"RMSE" -> Sqrt[Mean[(yTrue - yPred)^2]],
    "MAE" -> Mean[Abs[yTrue - yPred]], "n" -> Length[yTrue]|>;

(* Матрица год x месяц из Raw: строки группируются по году (годы в
   состоянии упорядочены, GatherBy сохраняет порядок первого вхождения),
   строка группы - 12 месячных значений ACE; значения ACE должны быть
   машинными Real: с явной DistanceFunction KMeans не работает на
   точных числах (FindClusters::wrgmthdef) *)
yearMatrix[state_] :=
  GatherBy[state["Raw"], #[[1, 1]] &][[All, All, 2]];

(* Штраф k: сумма по кластерам квадратов расстояний строк-годов до
   центра кластера (Mean); центр вычитается из строк ПОСТРОЧНО через
   Map, потому что минус на матрице и векторе разной длины в WL не
   транслируется, а дает Thread::tdlen и нечисловой результат *)
clusterPenalty[mat_, lab_] :=
  Total@Table[
    Module[{cl = Pick[mat, lab, c], mu},
      mu = Mean[cl];
      Total[(# - mu)^2 & /@ cl, 2]],
    {c, DeleteDuplicates[lab]}];

(* Жаккар двух разбиений одного набора лет: доля пар лет, со-кластерных
   в обоих разбиениях, среди пар, со-кластерных хотя бы в одном; пары
   соответствуют строго верхнему треугольнику матрицы Outer[Equal, a, a]
   без диагонали; счет через Boole-матрицы (для 172 лет это 14706 пар,
   построчный перебор пар был бы слишком медленным) *)
partitionJaccard[a_, b_] :=
  Module[{n = Length[a], mask, ba, bb},
    mask = UpperTriangularize[ConstantArray[1, {n, n}], 1];
    ba = Boole[Outer[Equal, a, a]];
    bb = Boole[Outer[Equal, b, b]];
    Total[ba bb mask, 2]/Total[Unitize[ba + bb] mask, 2]];

(* Локоть: k с наибольшим расстоянием от точки (k, Mean[k]) до хорды,
   соединяющей крайние точки (kmin, Mean[kmin]) и (kmax, Mean[kmax]);
   при единственном k в диапазоне локтем считается само это k *)
elbowK[ks_, means_] :=
  Module[{pts, p1, p2, d},
    pts = Transpose[{ks, means}];
    If[Length[pts] === 1, Return[ks[[1]], Module]];
    p1 = pts[[1]]; p2 = pts[[-1]];
    d = Table[Abs[(p2[[1]] - p1[[1]]) (p1[[2]] - pts[[i, 2]]) -
         (p1[[1]] - pts[[i, 1]]) (p2[[2]] - p1[[2]])]/
       Norm[p2 - p1], {i, Length[pts]}];
    ks[[Last[Ordering[d]]]]];

(* Метки строк-годов из кластеров FindClusters: правило точка -> номер
   кластера; ClusteringComponents не используется, потому что для
   числовой матрицы год x месяц он возвращает метки по элементам
   (как для изображения), а не по строкам-точкам *)
clusterLabels[mat_, cls_] :=
  Module[{rule},
    rule = Association@Flatten[MapIndexed[Thread[#1 -> First[#2]] &, cls]];
    rule /@ mat];

(* ClusterYears: см. ::usage в публичной секции пакета; при nRuns = 1 SD
   полагается нулем (нет разброса по прогонам), Spread отсутствует *)
ClusterYears[state_, kRange_: Range[2, 8], nRuns_: 5] :=
  Module[{mat, per, ks, means, elbow},
    mat = yearMatrix[state];
    per = Association@Table[
      Module[{series, pens, js},
        (* Явная DistanceFunction -> SquaredEuclideanDistance: по
           умолчанию FindClusters предварительно обрабатывает данные,
           поэтому без явной функции расстояния разбиение не является
           фикспойнтом k-средних в исходной шкале (штраф при k = 5 и
           seed 20261129: около 202.7 тыс. против 113.8 тыс.) *)
        series = Table[clusterLabels[mat,
           FindClusters[mat, k, Method -> "KMeans",
            DistanceFunction -> SquaredEuclideanDistance,
            RandomSeeding -> 20261129 + j]], {j, 0, nRuns - 1}];
        pens = clusterPenalty[mat, #] & /@ series;
        js = partitionJaccard @@@ Subsets[series, {2}];
        k -> <|"Mean" -> Mean[pens],
          "SD" -> If[Length[pens] > 1, StandardDeviation[pens], 0],
          "Labels" -> First[series],
          "Jaccard" -> If[js === {}, Missing["NotAvailable"], Mean[js]]|>],
      {k, kRange}];
    ks = Keys[per];
    means = per[#]["Mean"] & /@ ks;
    elbow = elbowK[ks, means];
    <|"Penalty" -> Map[KeyTake[#, {"Mean", "SD"}] &, per],
      "ElbowK" -> elbow,
      "Clusters" -> Map[#["Labels"] &, per],
      "Spread" -> Map[#["Jaccard"] &, per]|>];

End[];

EndPackage[];
