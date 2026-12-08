(* M3Tests.wlt :: тесты модуля Atl`M3` (предобработка, семантический контроль качества, описательная статистика).
   Запуск — через TestReport из корня проекта (свежее ядро, текущий каталог — корень проекта).
   Глобальные переменные несут префикс m3*, потому что TestReport выполняет все .wlt в одном ядре;
   каждый тест имеет TestID, чтобы при прогоне каталога сбой относился к конкретному тесту.
   Особенность WL 15.0.1: TemporalData["Values"] возвращает TabularColumn, а не List, поэтому
   значения ряда перед сравнением с обычными списками извлекаются через Normal[]. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];

m3DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m3State0 = Atl`M2`Load[m3DataFile];
m3State = Atl`M3`Preprocess[m3State0];
m3Ace = Normal[m3State["TSAce"]["Values"]];
m3Hd = Normal[m3State["TSHD"]["Values"]];
m3Ctrl = EventSeries[{10, 20, 30, 40}, {{{2020, 1, 1}, {2020, 2, 1}, {2020, 3, 1}, {2020, 4, 1}}}];
m3Syn = <|"Raw" -> {{{2020, 1, 1}, 10., 1.}, {{2020, 2, 1}, 20., 2.}, {{2020, 3, 1}, 30., 3.}, {{2020, 4, 1}, 40., 4.}}, "Hash" -> "x"|>;

(* AnnualAggregate[]: контрольный пример — Mean 25, Total 100 для четырёх месяцев 2020 *)
VerificationTest[N[Normal[Atl`M3`AnnualAggregate[m3Ctrl, Mean]["Values"]]], {25.},
  TestID -> "M3-01 AnnualAggregate control Mean"];
VerificationTest[N[Normal[Atl`M3`AnnualAggregate[m3Ctrl]["Values"]]], {100.},
  TestID -> "M3-02 AnnualAggregate default is Total"];

(* AnnualAggregate[]: результат остаётся рядом EventSeries (без интерполяции), а окно —
   календарный год 2020 *)
VerificationTest[Head[Atl`M3`AnnualAggregate[m3Ctrl]], EventSeries,
  TestID -> "M3-03 AnnualAggregate returns EventSeries"];
VerificationTest[DateValue[First[Atl`M3`AnnualAggregate[m3Ctrl]["Times"]], "Year"], 2020,
  TestID -> "M3-04 AnnualAggregate calendar window year"];

(* Preprocess[]: синтетическое состояние за один год даёт годовую сумму, ключом
   которой служит целочисленный год *)
VerificationTest[Atl`M3`Preprocess[m3Syn]["Annual"], <|2020 -> 100.|>,
  TestID -> "M3-05 Preprocess synthetic annual total"];

(* Preprocess[]: оба ряда сохраняют все 2064 месячные записи — нули являются
   наблюдаемыми значениями, ничего не отброшено *)
VerificationTest[Length /@ {m3State["TSAce"]["Path"], m3State["TSHD"]["Path"]}, {2064, 2064},
  TestID -> "M3-06 Preprocess series length"];
VerificationTest[Head /@ {m3State["TSAce"], m3State["TSHD"]}, {EventSeries, EventSeries},
  TestID -> "M3-07 Preprocess series types"];
VerificationTest[
  {m3State["TSAce"]["Path"][[All, 2]] === m3State0["Raw"][[All, 2]],
   m3State["TSHD"]["Path"][[All, 2]] === m3State0["Raw"][[All, 3]]},
  {True, True},
  TestID -> "M3-08 Preprocess values identical to Raw"];
VerificationTest[{Count[m3Ace, 0.], Count[m3Hd, 0.]}, {1272, 1511},
  TestID -> "M3-09 Preprocess zero counts kept"];

(* Preprocess[]: EventSeries не интерполирует — дата между двумя записями даёт Missing *)
VerificationTest[MissingQ[m3State["TSAce"][AbsoluteTime[{1851, 1, 15}]]], True,
  TestID -> "M3-10 Preprocess no interpolation off-grid"];
VerificationTest[m3State["TSAce"][AbsoluteTime[{1851, 1, 1}]], 0.,
  TestID -> "M3-11 Preprocess on-grid lookup"];

(* Preprocess[]: календарная шкала остаётся без изменений (без индексной шкалы, без сдвига) *)
VerificationTest[(DateList[#][[1 ;; 3]] &) /@ m3State["TSAce"]["Times"], m3State0["Raw"][[All, 1]],
  TestID -> "M3-12 Preprocess calendar dates kept"];

(* Опорные значения описательной статистики:
   Skewness 3.5439, WL Kurtosis 19.7112, r 0.9749 *)
VerificationTest[Abs[Skewness[m3Ace] - 3.5439] < 10^-3, True,
  TestID -> "M3-13 Skewness ACE pin"];
VerificationTest[Abs[Kurtosis[m3Ace] - 19.7112] < 10^-3, True,
  TestID -> "M3-14 Kurtosis ACE pin (WL convention)"];
VerificationTest[Abs[Correlation[m3Ace, m3Hd] - 0.9749] < 10^-3, True,
  TestID -> "M3-15 Correlation ACE HD pin"];

(* Annual[]: опорная сумма за 1933 год, целочисленные ключи-годы,
   сохранение и календарное выравнивание *)
VerificationTest[Abs[m3State["Annual"][1933] - 258.6] < 0.05, True,
  TestID -> "M3-16 Annual 1933 pin"];
VerificationTest[Keys[m3State["Annual"]], Range[1851, 2022],
  TestID -> "M3-17 Annual keys are the years 1851-2022"];
VerificationTest[Abs[Total[Values[m3State["Annual"]]] - Total[m3Ace]] < 10^-6, True,
  TestID -> "M3-18 Annual totals conserve the series sum"];
VerificationTest[
  Max[Abs[Values[m3State["Annual"]] -
     Values[GroupBy[m3State0["Raw"], #[[1, 1]] &, Total[#[[All, 2]]] &]]]] < 10^-6,
  True,
  TestID -> "M3-19 Annual totals equal calendar-year sums of Raw"];

(* Stats[]: зеркально повторяет ряды, приводит эксцесс по обоим соглашениям и месячный профиль *)
VerificationTest[
  {m3State["Stats"]["ACE"]["Skewness"], m3State["Stats"]["ACE"]["Kurtosis"], m3State["Stats"]["Correlation"]} ===
   {Skewness[m3Ace], Kurtosis[m3Ace], Correlation[m3Ace, m3Hd]},
  True,
  TestID -> "M3-20 Stats mirror the series"];
VerificationTest[Abs[m3State["Stats"]["ACE"]["ExcessKurtosis"] - 16.7112] < 10^-3, True,
  TestID -> "M3-21 Stats excess kurtosis pin"];
VerificationTest[m3State["Stats"]["Monthly"][9]["ACE"]["NonZero"], 172,
  TestID -> "M3-22 Stats September non-zero ACE count"];

(* Preprocess[]: ключи от предыдущего модуля (Raw, SourcePath, Hash) передаются без изменений *)
VerificationTest[
  {m3State["Raw"] === m3State0["Raw"], m3State["Hash"] === m3State0["Hash"],
   m3State["SourcePath"] === m3State0["SourcePath"]},
  {True, True, True},
  TestID -> "M3-23 Preprocess keeps upstream keys"];

(* Stats[]: покрытие по полной выборке остальных ключей (среднее, дисперсия, медиана,
   квартили, числа нулей, ветвь HD и месячный профиль); мутант, обрабатывающий нули
   как пропущенные только внутри Stats, падает здесь *)
VerificationTest[
  {m3State["Stats"]["ACE"]["Mean"], m3State["Stats"]["ACE"]["Variance"], m3State["Stats"]["ACE"]["Median"],
   m3State["Stats"]["ACE"]["Quartiles"], m3State["Stats"]["ACE"]["Zeros"], m3State["Stats"]["ACE"]["NonZero"],
   m3State["Stats"]["HD"]["Skewness"], m3State["Stats"]["HD"]["Kurtosis"], m3State["Stats"]["HD"]["Zeros"],
   Table[m3State["Stats"]["Monthly"][m]["ACE"]["NonZero"], {m, 12}]} ===
   {Mean[m3Ace], Variance[m3Ace], Median[m3Ace], Quartiles[m3Ace], 1272, 792,
    Skewness[m3Hd], Kurtosis[m3Hd], 1511, {6, 1, 1, 3, 29, 81, 86, 152, 172, 155, 87, 19}},
  True,
  TestID -> "M3-26 Stats full-sample coverage"];
(* Stats[]: месячное среднее сохраняет нули (в январе 6 ненулевых значений из 172);
   сентябрьское среднее зафиксировано на контрольном значении 41.0727 *)
VerificationTest[
  {m3State["Stats"]["Monthly"][1]["ACE"]["Mean"] === Mean[Pick[m3Ace, m3State0["Raw"][[All, 1, 2]], 1]],
   Abs[m3State["Stats"]["Monthly"][9]["ACE"]["Mean"] - 41.0727] < 10^-3},
  {True, True},
  TestID -> "M3-27 Stats monthly mean keeps zeros"];

(* AnnualAggregate[]: окнам по календарным годам нужно начало в январе (окна привязаны
   к первому моменту времени); вход TimeSeries вне контракта и остаётся невычисленным *)
VerificationTest[
  Atl`M3`Preprocess[<|"Raw" -> {{{2020, 2, 1}, 1., 1.}, {{2020, 3, 1}, 2., 2.}, {{2021, 2, 1}, 3., 3.}}|>],
  $Failed,
  {Atl`M3`AnnualAggregate::start},
  TestID -> "M3-30 AnnualAggregate requires January start"];
VerificationTest[Head[Atl`M3`AnnualAggregate[TimeSeries[Normal[m3Ctrl]]]], Atl`M3`AnnualAggregate,
  TestID -> "M3-31 AnnualAggregate leaves TimeSeries unevaluated"];

(* AnnualAggregate[]: выравнивание Left ставит метку каждому окну в его начале — 1 января *)
VerificationTest[
  DateValue[First[Atl`M3`AnnualAggregate[m3State["TSAce"]]["Times"]], {"Year", "Month", "Day"}],
  {1851, 1, 1},
  TestID -> "M3-32 AnnualAggregate stamps windows at January 1"];

(* M3-33: ловит английские тексты usage и сообщений и загрузку пакета не как UTF-8:
   кириллица в строковых литералах верна только при Get[..., CharacterEncoding -> "UTF-8"];
   слова заданы кодовыми точками, потому что сам тест-файл ядро читает в кодировке по умолчанию *)
VerificationTest[
  {StringContainsQ[Atl`M3`AnnualAggregate::usage,
     FromCharacterCode[{1072, 1075, 1088, 1077, 1075, 1080, 1088, 1091, 1077, 1090}]],  (* агрегирует *)
   StringContainsQ[Atl`M3`Preprocess::usage,
     FromCharacterCode[{1087, 1088, 1080, 1085, 1080, 1084, 1072, 1077, 1090}]],  (* принимает *)
   StringContainsQ[Atl`M3`Preprocess::usage,
     FromCharacterCode[{1074, 1086, 1079, 1074, 1088, 1072, 1097, 1072, 1077, 1090}]],  (* возвращает *)
   StringContainsQ[Atl`M3`AnnualAggregate::start,
     FromCharacterCode[{1103, 1085, 1074, 1072, 1088, 1103}]]},  (* января *)
  ConstantArray[True, 4],
  TestID -> "M3-33 texts are Russian and UTF-8 decoded"];

(* Повторная загрузка: повторный Get в том же ядре должен проходить без сообщений
   и оставлять пакет работоспособным *)
VerificationTest[
  (Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
   Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
   Head[Atl`M3`AnnualAggregate[m3Ctrl]]),
  EventSeries,
  TestID -> "M3-25 M3 reload"];
