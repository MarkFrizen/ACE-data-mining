(* M6RegressionTests.wlt :: тесты модуля Atl`M6` (регрессия,
   ИНС, прогноз ARMA, базовые модели, метрики - см. ::usage в
   wl/M6Models.wl). Запуск из корня проекта:
   python aitool/wlt_probe.py wl/tests/M6RegressionTests.wlt --timeout 180 *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];

(* Прогрев TimeSeriesModelFit вне тестов: Predict и NetTrain прогревают
   фикстуры m6rPred/m6rAnn ниже, их первые вызовы грузят ML-подсистему
   здесь, а не в тестах *)
TimeSeriesModelFit[TimeSeries[Range[24]], {"AR", 1}];

(* Флаг готовности - по DownValues, потому что TestReport при чтении
   файла заранее создает символы из его текста как пустые, и проверка
   по Names дала бы ложный True *)
m6rLoaded = AllTrue[{Atl`M6`RegressionPredict, Atl`M6`NeuralPredict,
    Atl`M6`ForecastARMA, Atl`M6`Baselines, Atl`M6`ErrorMetrics},
   DownValues[#] =!= {} &];

(* Фикстуры на реальных данных: состояние и модели считаются один раз на
   файл, каждая - под флагом; в RED вместо них Missing["RED"] *)
m6rDataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m6rState = If[m6rLoaded,
   Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[
      Atl`M3`Preprocess[Atl`M2`Load[m6rDataFile]]]]],
   Missing["RED"]];
m6rBase = If[m6rLoaded, Atl`M6`Baselines[m6rState], Missing["RED"]];
m6rArima = If[m6rLoaded, Atl`M6`ForecastARMA[m6rState], Missing["RED"]];
m6rPred = If[m6rLoaded, Atl`M6`RegressionPredict[m6rState], Missing["RED"]];
m6rAnn = If[m6rLoaded, Atl`M6`NeuralPredict[m6rState], Missing["RED"]];

(* Векторы признаков test-строк: строго Lookup по Atl`M4`FeatureColumns[],
   потому что row[feat] считает список имен одним ключом и дает
   Missing["KeyAbsent", ...]; вход моделей - списки из десяти чисел,
   приведенные к машинному виду N[...] (NN-порты принимают только Real,
   а TestNorm содержит точные рациональные) *)
m6rFeat = Atl`M4`FeatureColumns[];
m6rTestRows = If[m6rLoaded, Normal[m6rState["TestNorm"]], {}];
m6rTestX = N[Lookup[#, m6rFeat]] & /@ m6rTestRows;

(* S60: контроль ForecastARMA - 60 месяцев 2019-2023 с известной
   сезонностью ace = 20 + 10 Sin[2 Pi (m-1)/12]; Split с границей 2022:
   train = 2019-2022 (48 строк), test = 2023 (12 строк), поэтому
   горизонт по умолчанию h = 12 покрывает test целиком *)
m6rSyn60 = Atl`M4`Split[<|"Raw" -> Flatten[
     Table[{{y, m, 1}, N[20 + 10 Sin[2 Pi (m - 1)/12]], 5},
       {y, 2019, 2023}, {m, 12}], 1]|>, 2022];

(* S48: контроль Baselines - 48 месяцев 2020-2023, значения ACE выписаны
   явно: 2020: 6..17, 2021: 11..22, 2022: 16..27, 2023: 21..32; граница
   2022: train = 2020-2022 (36 строк), test = 2023 (12 строк). Тогда
   SeasonalNaive(t) для месяцев 2023 = ACE 2022 года = {16..27}, а
   климатология календарного месяца m = Mean{5+m, 10+m, 15+m} = 10+m =
   {11..22}; hd в расчет не входит, Baselines читает только Raw и Split *)
m6rAce48 = {6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17,
   11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22,
   16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27,
   21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32};
m6rSyn48 = Atl`M4`Split[<|"Raw" -> Table[
     {{2020 + Quotient[k - 1, 12], Mod[k - 1, 12] + 1, 1}, m6rAce48[[k]], 0},
     {k, 48}]|>, 2022];

(* M6R-01: тождество метрик на контрольном ряде - RMSE из ErrorMetrics
   совпадает с Sqrt["MeanSquare"], MAE - с "MeanDeviation"
   PredictorMeasurements на одних и тех же прогнозах; по одному свойству
   на вызов; в RED Atl`M6`ErrorMetrics не вычисляется, TrueQ дает False *)
VerificationTest[
  Module[{p, x, yTrue, pmMs, pmMd, m},
    p = Predict[Thread[Range[30] -> Range[30]^2]];
    x = Range[31, 40];
    yTrue = x^2;
    pmMs = PredictorMeasurements[p, Thread[x -> yTrue], "MeanSquare"];
    pmMd = PredictorMeasurements[p, Thread[x -> yTrue], "MeanDeviation"];
    m = Atl`M6`ErrorMetrics[yTrue, p[x]];
    TrueQ[Abs[Sqrt[pmMs] - m["RMSE"]] < 10^-8 &&
      Abs[pmMd - m["MAE"]] < 10^-8]],
  True,
  TestID -> "M6R-01 ErrorMetrics identity with PredictorMeasurements"];

(* M6R-02: ForecastARMA на синтетическом 60-месячном state: длина
   прогноза 12, все значения числовые, три ключа на месте, "Model" -
   одна из пяти фамилий; в RED ветка If возвращает False *)
VerificationTest[
  If[! m6rLoaded, False,
   Module[{f},
    f = Atl`M6`ForecastARMA[m6rSyn60];
    TrueQ[Length[f["Forecast"]] === 12 && VectorQ[f["Forecast"], NumericQ] &&
      KeyExistsQ[f, "Model"] && KeyExistsQ[f, "AIC"] &&
      KeyExistsQ[f, "Forecast"] &&
      MemberQ[{"AR(1)", "AR(2)", "MA(1)", "MA(2)", "ARMA(1,1)"}, f["Model"]]]]],
  True,
  TestID -> "M6R-02 ForecastARMA h=12 on control series"];

(* M6R-03: Baselines на синтетическом 48-месячном state со значениями,
   проверенными вручную (см. комментарий к S48); сравнение через ==,
   чтобы проходили и точные, и машинные числа; в RED TrueQ дает False *)
VerificationTest[
  Module[{b, sn, cl},
    b = Atl`M6`Baselines[m6rSyn48];
    sn = b["SeasonalNaive"];
    cl = b["Climatology"];
    TrueQ[sn == {16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27} &&
      cl == {11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22}]],
  True,
  TestID -> "M6R-03 Baselines hand-checked on synthetic state"];

(* M6R-04: Baselines и прогнозы на реальных данных (за флагом): длины
   векторов = 624 = Length[Split[Test]]; SeasonalNaive[[1]] - ACE строки
   1429 (1970-01, месяц t-12 для первой test-строки 1441 = 1971-01);
   длины прогнозов RegressionPredict и NeuralPredict на признаках
   TestNorm = 624, все значения числовые; ForecastARMA дает 12 значений *)
VerificationTest[
  If[! m6rLoaded, False,
   Module[{sn, cl, reg, ann, ar},
    sn = m6rBase["SeasonalNaive"];
    cl = m6rBase["Climatology"];
    reg = m6rPred[m6rTestX];
    ann = m6rAnn[m6rTestX];
    ar = m6rArima["Forecast"];
    TrueQ[Length[sn] === 624 && Length[cl] === 624 &&
      Length[m6rState["Split"]["Test"]] === 624 &&
      sn[[1]] == m6rState["Raw"][[1429, 2]] &&
      Length[reg] === 624 && VectorQ[reg, NumericQ] &&
      Length[ann] === 624 && VectorQ[ann, NumericQ] &&
      Length[ar] === 12]]],
  True,
  TestID -> "M6R-04 Baselines and forecasts on real data"];

(* M6R-05: воспроизводимость ForecastARMA и RegressionPredict - вторые
   вызовы на том же state дают те же "Forecast" и "Model" (===) и ===
   одинаковые прогнозы регрессии на m6rTestX *)
VerificationTest[
  If[! m6rLoaded, False,
   Module[{a2, p2},
    a2 = Atl`M6`ForecastARMA[m6rState];
    p2 = Atl`M6`RegressionPredict[m6rState][m6rTestX];
    TrueQ[a2["Forecast"] === m6rArima["Forecast"] &&
      a2["Model"] === m6rArima["Model"] &&
      p2 === m6rPred[m6rTestX]]]],
  True,
  TestID -> "M6R-05 ARMA and regression reproducible"];

(* M6R-06: воспроизводимость NeuralPredict при фиксированном seed - два
   вызова дают одинаковые прогнозы на признаках TestNorm (=== либо
   расхождение меньше 10^-10) *)
VerificationTest[
  If[! m6rLoaded, False,
   Module[{p1, p2, d},
    p1 = m6rAnn[m6rTestX];
    p2 = Atl`M6`NeuralPredict[m6rState][m6rTestX];
    d = p1 - p2;
    TrueQ[p1 === p2 ||
      (VectorQ[p1, NumericQ] && VectorQ[p2, NumericQ] &&
        Max[Abs[d]] < 10^-10)]]],
  True,
  TestID -> "M6R-06 ANN reproducible with seed"];
