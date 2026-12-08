(* M1Tests.wlt :: тесты модуля Atl`M1` (окружение и воспроизводимость).
   Запуск — через TestReport из корня проекта (свежее ядро, текущий каталог — корень проекта).
   Get[] вместо Needs[] выбран намеренно: повторный Get перезагружает пакет и
   восстанавливает каждый символ, тогда как Needs[] ничего не делает, если контекст уже в $Packages. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];

(* Возвращаемые значения Init[] и ключи EnvReport[] *)
VerificationTest[Atl`M1`Init[]["Seed"], 20261129];
VerificationTest[Atl`M1`Init[]["TimeZone"], 0];
VerificationTest[
  Atl`M1`EnvReport[]["HashReference"],
  "2b965c0058008260068e73607a7ee01c201e04c9a35ac82a47cf69857d1154b7"
];
VerificationTest[StringContainsQ[Atl`M1`EnvReport[]["Version"], "15.0.1"], True];

(* Поведенческие тесты: Init[] действительно применяет настройки к ядру *)
VerificationTest[($TimeZone = 11; Atl`M1`Init[]; $TimeZone), 0];
VerificationTest[
  (Atl`M1`Init[]; RandomInteger[{0, 10^9}]) === (Atl`M1`Init[]; RandomInteger[{0, 10^9}]),
  True
];
(* Init[] задаёт генератор литеральной затравкой: первый розыгрыш — как у SeedRandom[20261129] *)
VerificationTest[
  (Atl`M1`Init[]; RandomInteger[{0, 10^9}]) === (SeedRandom[20261129]; RandomInteger[{0, 10^9}]),
  True
];

(* Структурная проверка хеш-константы: ровно 64 шестнадцатеричных символа *)
VerificationTest[StringMatchQ[Atl`M1`HashReference, Repeated[HexadecimalCharacter, {64}]], True];

(* M1-10: ловит английские тексты usage и загрузку пакета не как UTF-8:
   кириллица в строковых литералах верна только при Get[..., CharacterEncoding -> "UTF-8"];
   слова заданы кодовыми точками, потому что сам тест-файл ядро читает в кодировке по умолчанию *)
VerificationTest[
  {StringContainsQ[Atl`M1`Init::usage,
     FromCharacterCode[{1080, 1085, 1080, 1094, 1080, 1072, 1083, 1080, 1079, 1080, 1088, 1091, 1077, 1090}]],  (* инициализирует *)
   StringContainsQ[Atl`M1`EnvReport::usage,
     FromCharacterCode[{1072, 1089, 1089, 1086, 1094, 1080, 1072, 1094, 1080, 1102}]],  (* ассоциацию *)
   StringContainsQ[Atl`M1`Seed::usage,
     FromCharacterCode[{1079, 1072, 1090, 1088, 1072, 1074, 1082, 1072}]],  (* затравка *)
   StringLength[Atl`M1`HashReference::usage] > 0},
  ConstantArray[True, 4],
  TestID -> "M1-10 texts are Russian and UTF-8 decoded"];

(* Повторная загрузка: повторный Get в том же ядре должен проходить без сообщений (без Set::wrsym от
   Protected-констант), оставляя пакет работоспособным; другие тестовые файлы загружают M1 снова *)
VerificationTest[
  (Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
   Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
   Atl`M1`Init[]["Seed"]),
  20261129
];
