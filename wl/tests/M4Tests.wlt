(* M4Tests.wlt :: тесты модуля Atl`M4` (хронологическое разбиение, признаки
   без утечки, нормализация только по train).
   Запуск через TestReport из корня проекта (свежее ядро, cwd = корень проекта).
   Глобальные переменные имеют префикс m4*, потому что TestReport исполняет все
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
   файл; S10 / S24 / S36 / S36c / S26d - синтетические состояния с проверяемыми
   вручную значениями. *)
m4DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m4State = Atl`M3`Preprocess[Atl`M2`Load[m4DataFile]];
m4Raw = m4State["Raw"];
m4Ace = m4Raw[[All, 2]];
m4S10 = <|"Raw" -> Table[{{2020, m, 1}, m, 11 - m}, {m, 10}]|>;
m4S24 = <|"Raw" -> Table[{{2020 + Quotient[m - 1, 12], Mod[m - 1, 12] + 1, 1}, m,
     If[OddQ[m], 1, 0]}, {m, 24}]|>;
m4S36 = <|"Raw" -> Table[{{2020 + Quotient[m - 1, 12], Mod[m - 1, 12] + 1, 1}, m,
     If[OddQ[m], 1, 0]}, {m, 36}]|>;
m4S36c = <|"Raw" -> Table[{{2020 + Quotient[m - 1, 12], Mod[m - 1, 12] + 1, 1}, m, 0},
     {m, 36}]|>;
(* S26d: 13 дневных строк в 2020 и 13 в 2021 - при границе 2020 у lag12 ровно
   ОДНО не-Missing значение train *)
m4S26d = <|"Raw" -> Join[Table[{{2020, 1, d}, d, d}, {d, 13}],
     Table[{{2021, 1, d}, d, d}, {d, 13}]]|>;
m4Feat = Atl`M4`FeatureColumns[];
m4F = Atl`M4`Features[m4State];
m4F10 = Atl`M4`Features[m4S10];
m4Tr = Atl`M4`Split[m4State]["Split"]["Train"];
m4Te = Atl`M4`Split[m4State]["Split"]["Test"];
m4Ns = Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[m4State]]];
m4Ns2 = Atl`M4`Normalize[Atl`M4`Split[Atl`M4`Features[m4S36], 2021], "Standardize"];
m4Ns3 = Atl`M4`Normalize[Atl`M4`Split[Atl`M4`Features[m4S36c], 2021]];
m4Ns4 = Atl`M4`Normalize[Atl`M4`Split[Atl`M4`Features[m4S36c], 2021], "Standardize"];

(* Чтение столбцов: столбец признаков из набора Features или из именованного
   ключа набора (TrainNorm / TestNorm) *)
col[st_, c_String] := Normal[st["Features"]][[All, c]];
col[st_, key_String, c_String] := Normal[st[key]][[All, c]];

(* M4-01: ловит жестко зашитую границу по умолчанию, отличную от 1970, и Split,
   не добавляющий ключ "Split" *)
VerificationTest[Atl`M4`Split[m4State]["Split"]["Boundary"], 1970,
  TestID -> "M4-01 Split default boundary"];

(* M4-02: ловит неверную пропорцию разбиения и смещение на единицу у границы *)
VerificationTest[{Length[m4Tr], Length[m4Te]}, {1440, 624},
  TestID -> "M4-02 Split sizes 1440/624"];

(* M4-03: ловит пересекающиеся или с дырами списки индексов train/test и
   нехронологическое распределение строк по частям *)
VerificationTest[
  {Union[m4Tr, m4Te] == Range[2064], Intersection[m4Tr, m4Te] == {},
   m4Tr == Range[1440], m4Te == Range[1441, 2064]},
  {True, True, True, True},
  TestID -> "M4-03 Split partition chronological"];

(* M4-04: ловит игнорируемый аргумент границы (вместо него используется
   значение по умолчанию) и сравнение границы с месяцем вместо года *)
VerificationTest[
  Module[{s = Atl`M4`Split[m4State, 1960]},
    {s["Split"]["Boundary"], Length[s["Split"]["Train"]],
     Length[s["Split"]["Test"]], s["Split"]["Train"] == Range[1320]}],
  {1960, 1320, 744, True},
  TestID -> "M4-04 Split custom boundary 1960"];

(* M4-05: ловит границу, оставляющую train или test пустым (1850 < первый
   год 1851, 2022 = последний год) *)
VerificationTest[Atl`M4`Split[m4State, 1850], $Failed, {Atl`M4`Split::boundary},
  TestID -> "M4-05b Split boundary empty train"];
VerificationTest[Atl`M4`Split[m4State, 2022], $Failed, {Atl`M4`Split::boundary},
  TestID -> "M4-05c Split boundary empty test"];

(* M4-05d: ловит нечисловую границу, возвращающую пустые Train/Test вместо
   громкого сбоя *)
VerificationTest[Atl`M4`Split[m4State, {1970}], $Failed,
  {Atl`M4`Split::boundary},
  TestID -> "M4-05d Split non-numeric boundary"];

(* M4-06: ловит переименованный, отсутствующий или переставленный столбец
   признаков (M5 и M6 потребляют ровно этот список) *)
VerificationTest[Atl`M4`FeatureColumns[],
  {"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1", "hd_lag12",
   "roll_mean_3", "cum_season", "month_sin", "month_cos"},
  TestID -> "M4-06 FeatureColumns list"];

(* M4-07: ловит измененный порядок столбцов или переименованные ключи в
   строках Features *)
VerificationTest[Keys[Normal[m4F["Features"]][[1]]],
  {"Date", "ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1", "hd_lag12",
   "roll_mean_3", "cum_season", "month_sin", "month_cos", "ace", "act"},
  TestID -> "M4-07 Features key order"];

(* M4-08: ловит удаленные или переставленные строки (строка i из Features
   должна быть строкой i из Raw) и построитель признаков, переставляющий
   значения *)
VerificationTest[
  {Length[Normal[m4F["Features"]]], col[m4F, "Date"] == m4Raw[[All, 1]],
   col[m4F, "ace"] == m4Ace, col[Atl`M4`Features[m4S24], "ace"] == Range[24]},
  {2064, True, True, True},
  TestID -> "M4-08 Features row alignment"];

(* M4-09: ловит act, вычисленный из HD вместо ACE (553 ненулевых месяца HD
   дают иной итог, чем 792 ненулевых месяца ACE) *)
VerificationTest[
  {col[m4F, "act"] == (Boole[# > 0] & /@ m4Ace),
   Total[col[m4F, "act"]] == Count[m4Ace, x_ /; x > 0],
   Total[col[m4F, "act"]] == 792},
  {True, True, True},
  TestID -> "M4-09 act target from ACE"];

(* M4-10: ловит лаг со смещением на единицу в голове серии (строка 13 lag12
   должна соответствовать x(1), а не x(2)), построитель, теряющий ведущие
   Missing, и дрейф индекса лага на реальной серии (ненулевой оракул
   1933-09: нули не различают лаги 2/3/4) *)
VerificationTest[
  {AllTrue[col[m4F, "ace_lag12"][[1 ;; 12]], MissingQ],
   col[m4F, "ace_lag12"][[13]] == m4Ace[[1]],
   col[m4F, "hd_lag12"][[13]] == m4Raw[[1, 3]],
   MissingQ[col[m4F, "ace_lag1"][[1]]],
   col[m4F, "ace_lag1"][[2]] == m4Ace[[1]],
   AllTrue[col[m4F, "roll_mean_3"][[1 ;; 3]], MissingQ],
   col[m4F, "roll_mean_3"][[4]] == Mean[m4Ace[[1 ;; 3]]],
   col[m4F, "hd_lag12"][[1005]] == m4Raw[[993, 3]]},
  ConstantArray[True, 8],
  TestID -> "M4-10 Missing lags on real data"];

(* M4-11: ловит неверную фазу месяца (Sin[2 Pi m/12] вместо
   Sin[2 Pi (m - 1)/12]) и преждевременный N[], ломающий точные значения *)
VerificationTest[
  {col[m4F10, "month_sin"][[{1, 4, 7, 10}]],
   col[m4F10, "month_cos"][[{1, 4, 7, 10}]]},
  {{0, 1, 0, -1}, {1, 0, -1, 0}},
  TestID -> "M4-11 month encoding exact values"];

(* M4-12: ловит даты, не являющиеся строго возрастающими *)
VerificationTest[Atl`M4`Features[<|"Raw" -> Reverse[m4S10["Raw"]]|>], $Failed,
  {Atl`M4`Features::unsorted},
  TestID -> "M4-12b Features unsorted raw"];

(* M4-13: ловит построитель признаков, читающий объекты EventSeries (TSAce /
   TSHD) вместо Raw - подмена их на "bogus" не должна ничего менять *)
VerificationTest[
  Normal[Atl`M4`Features[
     Join[m4State, <|"TSAce" -> "bogus", "TSHD" -> "bogus"|>]]["Features"]] ===
   Normal[m4F["Features"]],
  True,
  TestID -> "M4-13 Features ignore series objects"];

(* M4-14: ловит нормализацию, меняющую местами размеры train/test, портящую
   проходные столбцы (Date, ace, act), теряющую проход Missing или структуру
   параметров *)
VerificationTest[
  {SubsetQ[Keys[m4Ns], {"NormParams", "TrainNorm", "TestNorm"}],
   m4Ns["NormParams"]["Method"] == "MinMax",
   Keys[m4Ns["NormParams"]["Features"]] == m4Feat,
   {Length[Normal[m4Ns["TrainNorm"]]], Length[Normal[m4Ns["TestNorm"]]]} == {1440, 624},
   Keys[Normal[m4Ns["TrainNorm"]][[1]]] == Keys[Normal[m4F["Features"]][[1]]],
   col[m4Ns, "TrainNorm", "ace"] == m4Ace[[1 ;; 1440]],
   col[m4Ns, "TestNorm", "act"] == col[m4F, "act"][[1441 ;; 2064]],
   col[m4Ns, "TrainNorm", "Date"] == m4Raw[[1 ;; 1440, 1]],
   AllTrue[col[m4Ns, "TrainNorm", "ace_lag12"][[1 ;; 12]], MissingQ]},
  ConstantArray[True, 9],
  TestID -> "M4-14 Normalize structure MinMax"];

(* M4-15: ловит параметры, вычисленные по всем строкам - для каждого столбца,
   чей экстремум лежит в test (ace_lag1, hd_lag1), максимум train отобразился
   бы ниже 1 *)
VerificationTest[
  And @@ Flatten[
    Table[{Max[DeleteMissing[col[m4Ns, "TrainNorm", c]]] == 1,
      Min[DeleteMissing[col[m4Ns, "TrainNorm", c]]] == 0}, {c, m4Feat}]],
  True,
  TestID -> "M4-15 Normalize train range 0-1"];

(* M4-16: ловит Standardize с sd генеральной совокупности или параметрами не
   из той выборки (среднее train сместилось бы с 0); S36 с границей 2021 дает
   каждому столбцу признаков не-Missing значение train, поэтому
   проверяются все десять столбцов; среднее lag-12 закреплено точным
   рациональным 13/2; сравнение sd числовое, потому что точный символический
   sd может не упроститься автоматически до 1 *)
VerificationTest[
  {m4Ns2["NormParams"]["Method"] == "Standardize",
   And @@ Table[
     With[{v = DeleteMissing[col[m4Ns2, "TrainNorm", c]]},
       Abs[N[Mean[v]]] < 10^-10 && Abs[N[StandardDeviation[v]] - 1] < 10^-10],
     {c, m4Feat}],
   m4Ns2["NormParams"]["Features"]["ace_lag12"]["Mean"] == 13/2},
  {True, True, True},
  TestID -> "M4-16 Normalize Standardize train mean 0 sd 1"];

(* M4-17: ловит 0/0 Indeterminate или ненулевое заполнение для постоянного
   столбца (преобразование x' = 0 без сообщений); S36c с границей 2021
   закрепляет правило постоянного столбца для hd_lag1 и hd_lag12 *)
VerificationTest[
  {m4Ns3["NormParams"]["Features"]["hd_lag1"] == <|"Min" -> 0, "Max" -> 0|>,
   m4Ns3["NormParams"]["Features"]["hd_lag12"] == <|"Min" -> 0, "Max" -> 0|>,
   Union[DeleteMissing[col[m4Ns3, "TrainNorm", "hd_lag1"]]] == {0},
   Union[DeleteMissing[col[m4Ns3, "TestNorm", "hd_lag1"]]] == {0},
   Union[DeleteMissing[col[m4Ns3, "TrainNorm", "hd_lag12"]]] == {0},
   Union[DeleteMissing[col[m4Ns3, "TestNorm", "hd_lag12"]]] == {0}},
  ConstantArray[True, 6],
  TestID -> "M4-17 Normalize constant column zero transform"];

(* M4-17b: ловит MinMax, отвергающий столбец train из одного значения; одно
   не-Missing значение - постоянный столбец и должно отображаться в 0 молча *)
VerificationTest[
  AssociationQ[Atl`M4`Normalize[Atl`M4`Split[Atl`M4`Features[m4S26d], 2020]]],
  True,
  TestID -> "M4-17b Normalize constant column MinMax single value"];

(* M4-17c: ловит Standardize, делящий на нулевое выборочное sd на постоянных
   столбцах; в параметрах SD -> 0 и столбец отображается в 0 *)
VerificationTest[
  {m4Ns4["NormParams"]["Features"]["hd_lag1"] == <|"Mean" -> 0, "SD" -> 0|>,
   m4Ns4["NormParams"]["Features"]["hd_lag12"] == <|"Mean" -> 0, "SD" -> 0|>,
   Union[DeleteMissing[col[m4Ns4, "TrainNorm", "hd_lag1"]]] == {0},
   Union[DeleteMissing[col[m4Ns4, "TestNorm", "hd_lag1"]]] == {0},
   Union[DeleteMissing[col[m4Ns4, "TrainNorm", "hd_lag12"]]] == {0},
   Union[DeleteMissing[col[m4Ns4, "TestNorm", "hd_lag12"]]] == {0}},
  ConstantArray[True, 6],
  TestID -> "M4-17c Normalize constant column Standardize"];

(* M4-18: ловит молчаливое принятие неизвестного метода и недостаток
   не-Missing train-значений (на S24 с границей 2020 у столбцов lag-12 нет
   не-Missing значений train) *)
VerificationTest[
  Atl`M4`Normalize[Atl`M4`Split[Atl`M4`Features[m4S36], 2021], "Bogus"], $Failed,
  {Atl`M4`Normalize::method},
  TestID -> "M4-18c Normalize unknown method"];
VerificationTest[
  Atl`M4`Normalize[Atl`M4`Split[Atl`M4`Features[m4S24], 2020]], $Failed,
  {Atl`M4`Normalize::notrain},
  TestID -> "M4-18d Normalize no train values for lag12"];

(* M4-18f: ловит Standardize, выполняющийся на одном не-Missing значении
   train; StandardDeviation[{x}] не определена, поэтому столбец должен
   отклониться с ::notrain *)
VerificationTest[
  Atl`M4`Normalize[Atl`M4`Split[Atl`M4`Features[m4S26d], 2020], "Standardize"],
  $Failed, {Atl`M4`Normalize::notrain},
  TestID -> "M4-18f Normalize Standardize needs two train values"];

(* M4-19: ловит пакет, небезопасный при перезагрузке (сообщение или сломанный
   символ после повторного Get) *)
VerificationTest[
  (Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}],
     CharacterEncoding -> "UTF-8"];
   Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}],
     CharacterEncoding -> "UTF-8"];
   Atl`M4`FeatureColumns[]),
  {"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1", "hd_lag12",
   "roll_mean_3", "cum_season", "month_sin", "month_cos"},
  TestID -> "M4-19 M4 reload"];

(* M4-20: ловит Split, сохраняющий устаревшие ключи нормализации (повторное
   разбиение обесценивает NormParams / TrainNorm / TestNorm) *)
VerificationTest[
  Module[{s = Atl`M4`Split[m4Ns, 1960]},
    {KeyExistsQ[s, "Split"], KeyExistsQ[s, "NormParams"],
     KeyExistsQ[s, "TrainNorm"], KeyExistsQ[s, "TestNorm"],
     Length[s["Split"]["Train"]]}],
  {True, False, False, False, 1320},
  TestID -> "M4-20 Split invalidates normalization"];

(* M4-21: ловит пересборку Features, сохраняющую устаревшие ключи нормализации;
   Features сохраняет Split, поэтому Features[Split[state]] остается легальным *)
VerificationTest[
  Module[{f = Atl`M4`Features[m4Ns]},
    {KeyExistsQ[f, "Split"], KeyExistsQ[f, "Features"],
     KeyExistsQ[f, "NormParams"], KeyExistsQ[f, "TrainNorm"],
     KeyExistsQ[f, "TestNorm"], f["Split"]["Boundary"]}],
  {True, True, False, False, False, 1970},
  TestID -> "M4-21 Features invalidates normalization keeps split"];

(* M4-22: ловит английские тексты сообщений и usage, а также загрузку
   пакета не как UTF-8: кириллица в строковых литералах верна только при
   Get[..., CharacterEncoding -> "UTF-8"]; слова заданы кодовыми точками,
   потому что сам тест-файл ядро читает в кодировке по умолчанию *)
VerificationTest[
  {StringContainsQ[Atl`M4`Split::boundary,
     FromCharacterCode[{1075, 1088, 1072, 1085, 1080, 1094}]],
   StringContainsQ[Atl`M4`Features::usage,
     FromCharacterCode[{1087, 1088, 1080, 1079, 1085, 1072, 1082, 1086, 1074}]],
   StringContainsQ[Atl`M4`Normalize::notrain,
     FromCharacterCode[{1089, 1090, 1086, 1083, 1073, 1094, 1072}]],
   StringContainsQ[Atl`M4`Normalize::method,
     FromCharacterCode[{1084, 1077, 1090, 1086, 1076}]] (* метод *)},
  ConstantArray[True, 4],
  TestID -> "M4-22 texts are Russian and UTF-8 decoded"];
