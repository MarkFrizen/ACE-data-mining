(* LTTests.wlt :: тесты на утечку для Atl`M4` - LT-01, LT-02, LT-03, LT-04,
   LT-06 и LT-07.
   Запуск через TestReport из корня проекта (свежее ядро, cwd = корень проекта).
   Глобальные переменные имеют префикс lt*, потому что TestReport исполняет все
   .wlt в одном ядре; каждый тест несет TestID, чтобы сбои были адресуемыми при
   прогоне каталога.
   Факт WL 15.0.1: ts["Values"] у TimeSeries/EventSeries - это TabularColumn, а
   не List; столбцы признаков читаются из Normal[ds] (список ассоциаций), а не
   из объекта серии. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];

(* Фикстуры: состояние на реальных данных и его признаки считаются один раз на
   файл; S10 / S24 / S24h / S36 - синтетические состояния с проверяемыми
   вручную значениями. *)
ltDataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
ltState = Atl`M3`Preprocess[Atl`M2`Load[ltDataFile]];
ltRaw = ltState["Raw"];
ltAce = ltRaw[[All, 2]];
ltFeat = Atl`M4`FeatureColumns[];
ltF = Atl`M4`Features[ltState];
ltS10 = <|"Raw" -> Table[{{2020, m, 1}, m, 11 - m}, {m, 10}]|>;
ltS24 = <|"Raw" -> Table[{{2020 + Quotient[m - 1, 12], Mod[m - 1, 12] + 1, 1}, m,
     If[OddQ[m], 1, 0]}, {m, 24}]|>;
ltS36 = <|"Raw" -> Table[{{2020 + Quotient[m - 1, 12], Mod[m - 1, 12] + 1, 1}, m,
     If[OddQ[m], 1, 0]}, {m, 36}]|>;
(* S24h: hd равен ace (m) вместо периодического шаблона с периодом 2, поэтому
   оракулы лагов hd ненулевые и не могут совпасть с лагами ace *)
ltS24h = <|"Raw" -> Table[{{2020 + Quotient[m - 1, 12], Mod[m - 1, 12] + 1, 1}, m, m},
     {m, 24}]|>;
ltF10 = Atl`M4`Features[ltS10];
ltF24 = Atl`M4`Features[ltS24];
ltF24h = Atl`M4`Features[ltS24h];

(* Чтение столбцов: столбец признаков из набора Features или из именованного
   ключа набора (TrainNorm / TestNorm) *)
col[st_, c_String] := Normal[st["Features"]][[All, c]];
col[st_, key_String, c_String] := Normal[st[key]][[All, c]];
(* rows: простой список ассоциаций за набором данных Features состояния *)
rows[st_] := Normal[st["Features"]];

(* LT-01: ловит лаг, читающий будущее (lag2(t) = x(t) или x(t+2)), индекс лага
   со смещением на единицу на реальной серии и оракулы окон, сравнивающие
   нули - нули не различают лаги 2/3/4, поэтому оракулы на реальных данных
   используют ненулевые значения *)
VerificationTest[
  {col[ltF10, "ace_lag2"] === {Missing["NotAvailable"], Missing["NotAvailable"],
     1, 2, 3, 4, 5, 6, 7, 8},
   col[ltF10, "ace_lag1"] === {Missing["NotAvailable"], 1, 2, 3, 4, 5, 6, 7, 8, 9},
   col[ltF10, "hd_lag1"] === {Missing["NotAvailable"], 10, 9, 8, 7, 6, 5, 4, 3, 2},
   col[ltF10, "ace_lag3"] === {Missing["NotAvailable"], Missing["NotAvailable"],
     Missing["NotAvailable"], 1, 2, 3, 4, 5, 6, 7},
   AllTrue[col[ltF10, "hd_lag12"], MissingQ],
   AllTrue[col[ltF10, "ace_lag12"], MissingQ],
   col[ltF24h, "hd_lag1"] === Join[{Missing["NotAvailable"]}, Range[23]],
   col[ltF24h, "hd_lag12"] ===
     Join[ConstantArray[Missing["NotAvailable"], 12], Range[12]],
   col[ltF, "ace_lag3"][[996]] == ltAce[[993]],
   col[ltF, "hd_lag12"][[1005]] == ltRaw[[993, 3]],
   col[ltF, "ace_lag12"][[1005]] == ltAce[[993]]},
  ConstantArray[True, 11],
  TestID -> "LT-01 lag uses only the past"];

(* LT-02: ловит скользящее окно, выровненное влево (или по центру), включающее
   x(t) - мутант MovingMap-LEFT вернет 9 вместо 8 в строке 10 у S10 *)
VerificationTest[
  {col[ltF10, "roll_mean_3"] === {Missing["NotAvailable"], Missing["NotAvailable"],
     Missing["NotAvailable"], 2, 3, 4, 5, 6, 7, 8},
   col[ltF, "roll_mean_3"][[4]] == Mean[ltAce[[1 ;; 3]]],
   col[ltF, "roll_mean_3"][[2000]] == Mean[ltAce[[1997 ;; 1999]]]},
  {True, True, True},
  TestID -> "LT-02 roll_mean_3 trailing window"];

(* LT-03: ловит любую зависимость признаков в t от x(t) или x(t + k), k >= 0
   (окно LEFT, окно по центру или одновременный член HD); последние три
   утверждения каждой части - проверки непустоты: возмущение должно было
   реально дойти до входов *)
VerificationTest[
  Module[{f24 = Atl`M4`Features[ltS24], s24p, f24p, rawP, fr},
    s24p = <|"Raw" -> MapIndexed[
       If[First[#2] >= 14, {#1[[1]], #1[[2]] + 100, #1[[3]] + 7}, #1] &,
       ltS24["Raw"]]|>;
    f24p = Atl`M4`Features[s24p];
    rawP = Module[{r = ltRaw},
      Do[r[[i, 2]] += 100; r[[i, 3]] += 7, {i, 1500, Length[r]}]; r];
    fr = Atl`M4`Features[Join[ltState, <|"Raw" -> rawP|>]];
    {rows[f24][[14, ltFeat]] === rows[f24p][[14, ltFeat]],
     rows[f24][[1 ;; 13, ltFeat]] === rows[f24p][[1 ;; 13, ltFeat]],
     rows[f24p][[15, "ace_lag1"]] == rows[f24][[15, "ace_lag1"]] + 100,
     rows[f24p][[15, "hd_lag1"]] == rows[f24][[15, "hd_lag1"]] + 7,
     rows[f24p][[14, "ace"]] == rows[f24][[14, "ace"]] + 100,
     rows[fr][[1500, ltFeat]] === rows[ltF][[1500, ltFeat]],
     rows[fr][[1 ;; 1499, ltFeat]] === rows[ltF][[1 ;; 1499, ltFeat]],
     rows[fr][[1501, "ace_lag1"]] == rows[ltF][[1501, "ace_lag1"]] + 100}],
  ConstantArray[True, 8],
  TestID -> "LT-03 features at t invariant to x(t+k)"];

(* LT-04: ловит параметры нормализации, вычисленные по полной выборке -
   параметры должны равняться экстремумам выборки train, а максимум test может
   превышать 1 (ровно 17/11 и 8/5 на целочисленной фикстуре S36 с границей
   2021, где каждый столбец, включая lag-12, имеет не-Missing значение train;
   реальные максимумы ACE/HD в test больше максимумов train, 174.1
   против 132.2 и 41.0 против 34.5) *)
VerificationTest[
  Module[{ns = Atl`M4`Normalize[Atl`M4`Split[Atl`M4`Features[ltS36], 2021]],
      nsR = Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[ltState]]]},
    {ns["NormParams"]["Features"]["ace_lag1"] == <|"Min" -> 1, "Max" -> 23|>,
     ns["NormParams"]["Features"]["ace_lag12"] == <|"Min" -> 1, "Max" -> 12|>,
     ns["NormParams"]["Features"]["hd_lag1"] == <|"Min" -> 0, "Max" -> 1|>,
     ns["NormParams"]["Features"]["roll_mean_3"] == <|"Min" -> 2, "Max" -> 22|>,
     ns["NormParams"]["Features"]["cum_season"] == <|"Min" -> 0, "Max" -> 123|>,
     Max[DeleteMissing[col[ns, "TrainNorm", "ace_lag1"]]] == 1,
     Min[DeleteMissing[col[ns, "TrainNorm", "ace_lag1"]]] == 0,
     Max[DeleteMissing[col[ns, "TestNorm", "ace_lag1"]]] == 17/11,
     Max[DeleteMissing[col[ns, "TestNorm", "roll_mean_3"]]] == 8/5,
     nsR["NormParams"]["Features"]["ace_lag1"]["Max"] == Max[ltAce[[1 ;; 1439]]],
     nsR["NormParams"]["Features"]["ace_lag1"]["Min"] == Min[ltAce[[1 ;; 1439]]],
     nsR["NormParams"]["Features"]["hd_lag1"]["Max"] == Max[ltRaw[[1 ;; 1439, 3]]],
     Max[DeleteMissing[col[nsR, "TestNorm", "ace_lag1"]]] > 1,
     Max[DeleteMissing[col[nsR, "TestNorm", "hd_lag1"]]] > 1}],
  ConstantArray[True, 14],
  TestID -> "LT-04 normalization parameters from train only"];

(* LT-06: ловит cum_season, включающий ACE(t) (возмущенное значение появилось
   бы на строку раньше), сумму сезона без перезапуска в январе и окно сезона
   не по тем месяцам; оракул на реальных данных читает только Raw и не
   зависит от Atl`M4` *)
VerificationTest[
  Module[{s24p, f24p},
    s24p = <|"Raw" -> MapIndexed[
       If[First[#2] >= 20, {#1[[1]], #1[[2]] + 100, #1[[3]]}, #1] &,
       ltS24["Raw"]]|>;
    f24p = Atl`M4`Features[s24p];
    {col[ltF24, "cum_season"][[1 ;; 12]] == {0, 0, 0, 0, 0, 0, 6, 13, 21, 30, 40, 51},
     col[ltF24, "cum_season"][[13 ;; 24]] ==
      {0, 0, 0, 0, 0, 0, 18, 37, 57, 78, 100, 123},
     col[f24p, "cum_season"][[20]] == 37,
     col[f24p, "cum_season"][[21]] == 157,
     And @@ Table[
       col[ltF, "cum_season"][[t]] ==
        Total[Cases[Take[ltRaw, t - 1],
          {d_, a_, _} /; d[[1]] == ltRaw[[t, 1, 1]] && d[[2]] >= 6 :> a]],
       {t, {300, 1000, 1500, 2064}}]}],
  ConstantArray[True, 5],
  TestID -> "LT-06 cum_season excludes ACE(t)"];

(* LT-07: ловит нехронологическое разбиение (граница внутри года, Max/Min по
   тройкам дат или пересекающиеся части); даты границы закреплены как
   декабрь 1970 / январь 1971 и декабрь 1960 / январь 1961, а последняя дата
   train должна сортироваться раньше первой даты test *)
VerificationTest[
  Module[{sp = Atl`M4`Split[ltState], sp2 = Atl`M4`Split[ltState, 1960]},
    {Max[ltRaw[[sp["Split"]["Train"], 1, 1]]] <
      Min[ltRaw[[sp["Split"]["Test"], 1, 1]]],
     ltRaw[[sp["Split"]["Train"][[-1]], 1]] == {1970, 12, 1},
     ltRaw[[sp["Split"]["Test"][[1]], 1]] == {1971, 1, 1},
     OrderedQ[{ltRaw[[sp["Split"]["Train"][[-1]], 1]],
       ltRaw[[sp["Split"]["Test"][[1]], 1]]}],
     ltRaw[[sp2["Split"]["Train"][[-1]], 1]] == {1960, 12, 1},
     ltRaw[[sp2["Split"]["Test"][[1]], 1]] == {1961, 1, 1},
     col[ltF, "Date"] == ltRaw[[All, 1]]}],
  ConstantArray[True, 7],
  TestID -> "LT-07 split is chronological"];
