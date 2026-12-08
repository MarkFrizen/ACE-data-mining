(* M2Tests.wlt :: тесты модуля Atl`M2` (загрузка данных и структурный контроль качества).
   Запуск — через TestReport из корня проекта (свежее ядро, текущий каталог — корень проекта).
   Глобальные переменные несут префикс m2*, потому что TestReport выполняет все .wlt в одном ядре;
   каждый тест имеет TestID, чтобы при прогоне каталога сбой относился к конкретному тесту. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];

m2DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];

m2State = Atl`M2`Load[m2DataFile];
m2Qc = Atl`M2`StructuralQC[m2State];

(* Load[]: исходная таблица содержит 2064 месячные записи *)
VerificationTest[Length[m2State["Raw"]], 2064,
  TestID -> "M2-01 Load raw length"];

(* Load[]: даты — целочисленные тройки {y, m, d}; ACE/HD — вещественные числа машинной
   точности, каким бы путём разбора ни пошёл Import (это зависит от того, является ли путь к файлу ASCII) *)
VerificationTest[
  MatchQ[m2State["Raw"], {{{_Integer, _Integer, _Integer}, _Real, _Real} ..}],
  True,
  TestID -> "M2-02 Load raw shape"];

(* Load[]: нули — наблюдаемые значения, они проходят загрузку без изменений (ACE 1272, HD 1511) *)
VerificationTest[
  {Count[m2State["Raw"][[All, 2]], _?(# == 0 &)], Count[m2State["Raw"][[All, 3]], _?(# == 0 &)]},
  {1272, 1511},
  TestID -> "M2-03 Load zero counts"];

(* StructuralQC[]: числа строк и столбцов, отсутствие пропущенных ячеек и дубликатов дат *)
VerificationTest[m2Qc["Rows"], 2064, TestID -> "M2-04 QC rows"];
VerificationTest[m2Qc["Cols"], 3, TestID -> "M2-05 QC cols"];
VerificationTest[m2Qc["Missing"], 0, TestID -> "M2-06 QC missing"];
VerificationTest[m2Qc["Duplicates"], 0, TestID -> "M2-07 QC duplicates"];

(* StructuralQC[]: строки образуют полную месячную сетку 1851-01 .. 2022-12 *)
VerificationTest[
  Length[DateRange[{1851, 1, 1}, {2022, 12, 1}, "Month"]],
  m2Qc["Rows"],
  TestID -> "M2-08 QC monthly grid"];

(* StructuralQC[]: хеш файла совпадает с эталонным хешем M1 *)
VerificationTest[m2Qc["HashMatch"], True, TestID -> "M2-09 QC hash match"];

(* StructuralQC[]: охват дат — с января 1851 по декабрь 2022 *)
VerificationTest[m2Qc["DateRange"], {{1851, 1, 1}, {2022, 12, 1}},
  TestID -> "M2-10 QC date range"];

(* StructuralQC[]: логика обнаружения на синтетическом состоянии — одна пропущенная
   ячейка, один дубликат даты, посторонний хеш (приведённые выше тесты на чистых
   данных не отличают реальное число от заглушки, возвращающей 0) *)
VerificationTest[
  Atl`M2`StructuralQC[
    <|"Raw" -> {{{1851, 1, 1}, 0., 0}, {{1851, 1, 1}, 1.2, 3}, {{1851, 2, 1}, "n/a", 1},
      {{1851, 3, 1}, 2, 4}},
      "Hash" -> "deadbeef"|>],
  <|"Rows" -> 4, "Cols" -> 3, "Missing" -> 1, "Duplicates" -> 1, "Hash" -> "deadbeef",
    "HashMatch" -> False, "DateRange" -> {{1851, 1, 1}, {1851, 3, 1}}|>,
  TestID -> "M2-11 QC synthetic detection"];

(* StructuralQC[]: состояние без ключа хеша даёт Hash None и HashMatch False без сообщений *)
VerificationTest[
  Atl`M2`StructuralQC[<|"Raw" -> {{{1851, 1, 1}, 0., 0}}|>],
  <|"Rows" -> 1, "Cols" -> 3, "Missing" -> 0, "Duplicates" -> 0, "Hash" -> None,
    "HashMatch" -> False, "DateRange" -> {{1851, 1, 1}, {1851, 1, 1}}|>,
  TestID -> "M2-12 QC no hash key"];

(* M2-18: ловит английские тексты usage и загрузку пакета
   не как UTF-8: кириллица в строковых литералах верна только при
   Get[..., CharacterEncoding -> "UTF-8"]; слова заданы кодовыми точками,
   потому что сам тест-файл ядро читает в кодировке по умолчанию *)
VerificationTest[
  {StringContainsQ[Atl`M2`Load::usage,
     FromCharacterCode[{1080, 1084, 1087, 1086, 1088, 1090, 1080, 1088, 1091, 1077, 1090}]],  (* импортирует *)
   StringContainsQ[Atl`M2`StructuralQC::usage,
      FromCharacterCode[{1074, 1086, 1079, 1074, 1088, 1072, 1097, 1072, 1077, 1090}]]},  (* возвращает *)
  ConstantArray[True, 2],
  TestID -> "M2-18 texts are Russian and UTF-8 decoded"];

(* Повторная загрузка: повторный Get в том же ядре должен проходить без сообщений
   (другие тестовые файлы снова загружают M2) и оставлять пакет работоспособным *)
VerificationTest[
  (Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
   Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
   Atl`M2`StructuralQC[<|"Raw" -> {{{1851, 1, 1}, 0., 0}}, "Hash" -> "x"|>]["Rows"]),
  1,
  TestID -> "M2-17 M2 reload"];
