(* C3IntegrationTests.wlt :: интеграционный тест описательной ветви C-3:
   ассоциативные правила (Atl`M9`) и бикластеры (Atl`M10`) в конвейере.
   Проверяет контракты M9 и M10 на реальных данных с порогами,
   утвержденными владельцем 09.12.2026 (minSupport = 0.05, minConfidence =
   0.6, delta = 1; параметры бикластеризации maxCount = 5, minRows = 5,
   minCols = 3 - значения по умолчанию, подтвержденные калибровкой),
   новые функции Atl`M8` (AssociationTable, BiclusterTable, BiclusterPlot)
   и экспорт новых ключей состояния Association и Biclusters через
   Atl`M8`ExportJSON. Запуск из корня проекта (свежее ядро, cwd = корень):
   python aitool/wlt_probe.py wl/tests/C3IntegrationTests.wlt --timeout 120
   Флаг m12Loaded - по DownValues трех новых символов M8: TestReport при
   чтении файла заранее создает символы как пустые, и проверка по Names
   дала бы ложный True. Глобальные переменные имеют префикс m12*, потому
   что TestReport исполняет все .wlt в одном ядре; каждый тест несет
   TestID. Правило компактного Actual: сравнения обернуты в TrueQ/===,
   вызовы новых функций M8 спрятаны за флагом m12Loaded (в RED ветка If
   дает ConstantArray[False, n]); Actual в любом состоянии - числа, True/
   False и короткие списки, никогда не state, не Dataset и не модель.
   Вся тяжелая работа с реальными данными (M2-M4, AssociationStudy,
   FindBiclusters) выполняется один раз в преамбуле; функции M5-M7
   (обучение моделей) не вызываются - ветвь описательная.
   Кириллица в строках теста строится из кодов символов, а MD-файлы
   читаются по байтам в явном UTF-8: файл читается пробником без явной
   кодировки, и кириллица в строковом литерале могла бы исказиться; в
   комментариях кириллица безопасна. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M5Leakage.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M7Evaluate.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M8Report.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M9Association.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M10Bicluster.wl"}], CharacterEncoding -> "UTF-8"];

(* Флаг готовности новых функций M8 - только по DownValues *)
m12Loaded = AllTrue[{Atl`M8`AssociationTable, Atl`M8`BiclusterTable,
    Atl`M8`BiclusterPlot}, DownValues[#] =!= {} &];

(* Фикстуры на реальных данных: цепочка CSV -> M4 (Split -> Features ->
   Normalize), затем описательная ветвь C-3 один раз на файл - как в
   Run.wl: AssociationStudy и FindBiclusters с утвержденными порогами,
   флаг Degenerate - MSR выше порога либо размеры не выше минимальных.
   Пакеты M9/M10 зелевые и этим тестом не проверяются, поэтому вызовы не
   спрятаны за флаг; при нерегулярном результате список бикластеров
   подменяется пустым *)
m12DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m12Base = Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[
    Atl`M3`Preprocess[Atl`M2`Load[m12DataFile]]]]];
m12Assoc = Atl`M9`AssociationStudy[m12Base, 0.05, 0.6];
m12BicRaw = Atl`M10`FindBiclusters[m12Base, 1];
m12Bic = <|"Delta" -> 1, "MaxCount" -> 5, "MinRows" -> 5, "MinCols" -> 3,
  "Biclusters" -> If[ListQ[m12BicRaw],
    (Append[#, "Degenerate" -> TrueQ[#["MSR"] > 1 ||
        Length[#["Years"]] <= 5 || Length[#["Months"]] <= 3]] &) /@
     m12BicRaw, {}]|>;
m12State = Join[m12Base, <|"Association" -> m12Assoc, "Biclusters" -> m12Bic|>];

m12Dir = FileNameJoin[{$TemporaryDirectory, "atl_m12_test"}];
If[! DirectoryQ[m12Dir], CreateDirectory[m12Dir]];

(* кириллические строки - из кодов символов Unicode: «да», «нет» и шапки
   двух таблиц (AssociationTable и BiclusterTable) *)
m12Da = FromCharacterCode[{1076, 1072}];
m12Net = FromCharacterCode[{1085, 1077, 1090}];
m12HeadA = "| " <> StringRiffle[{
     FromCharacterCode[{8470}],
     FromCharacterCode[{1040, 1085, 1090, 1077, 1094, 1077, 1076, 1077, 1085, 1090}],
     FromCharacterCode[{1050, 1086, 1085, 1089, 1077, 1082, 1074, 1077, 1085, 1090}],
     "Support", "Confidence", "Lift"}, " | "] <> " |";
m12HeadB = "| " <> StringRiffle[{
     FromCharacterCode[{8470}],
     FromCharacterCode[{1051, 1077, 1090}],
     FromCharacterCode[{1052, 1077, 1089, 1103, 1094, 1099}],
     "MSR",
     FromCharacterCode[{1054, 1073, 1098, 1105, 1084}],
     FromCharacterCode[{1042, 1099, 1088, 1086, 1078, 1076, 1077, 1085}]}, " | "] <> " |";

(* чтение текстового файла по байтам в явном UTF-8 и разбиение на непустые
   строки (MD пишется в UTF-8, а кодировка ядра по умолчанию может быть
   другой); для отсутствующего файла BinaryReadList дает $Failed, и
   результат остается невычисленным - короткое выражение в Actual *)
m12Text[path_] := FromCharacterCode[BinaryReadList[path, "Byte"], "UTF-8"];
m12Lines[path_] := DeleteCases[StringSplit[m12Text[path], "\r\n" | "\n"], ""];

(* Синтетика M12-08: ассоциация из двух правил с заданными вручную
   рациональными метриками (первое: Support 1/2, Confidence 2/3, Lift 4/3;
   второе: 1/4, 1/2, 3/2) и один бикластер (2 года x 2 месяца, MSR 1/2,
   вырожденный по размерам); Raw - 24 строки двух лет по 12 месяцев, как
   у YearMatrix. Фикстура проверяет форматирование таблицы, а не майнинг *)
m12SynAssoc = <|"Thresholds" -> <||>, "Items" -> {"a", "b", "act"},
  "Transactions" -> {{"a", "act"}, {"a", "act"}, {"a"}, {"act"}},
  "Rules" -> {
    <|"Antecedent" -> {"a"}, "Consequent" -> {"act"},
      "Support" -> 1/2, "Confidence" -> 2/3, "Lift" -> 4/3|>,
    <|"Antecedent" -> {"a", "b"}, "Consequent" -> {"act"},
      "Support" -> 1/4, "Confidence" -> 1/2, "Lift" -> 3/2|>},
  "Counts" -> <|"TransactionCount" -> 4, "ItemCount" -> 3, "RuleCount" -> 2|>|>;
m12SynBic = <|"Delta" -> 1, "MaxCount" -> 5, "MinRows" -> 5, "MinCols" -> 3,
  "Biclusters" -> {<|"Years" -> {1851, 1852}, "Months" -> {1, 2},
      "MSR" -> 1/2, "Volume" -> 4, "Degenerate" -> True|>}|>;
m12SynState = <|"Raw" ->
    Flatten[Table[{{y, m, 1}, 1. m, 0.}, {y, {1851, 1852}}, {m, 12}], 1],
  "Association" -> m12SynAssoc, "Biclusters" -> m12SynBic|>;

(* M12-01: контракт M9 на реальных данных с утвержденными порогами:
   2064 транзакции, 18 элементов, 20 правил; у всех правил консеквент
   {act}, Lift > 1, Support и Confidence в (0, 1]; список упорядочен по
   убыванию Lift. При нерегулярном результате счетчики и правила
   подменяются пустыми - Actual остается коротким *)
VerificationTest[
  Module[{c, r},
    {c, r} = If[AssociationQ[m12Assoc],
      {Lookup[m12Assoc, "Counts", <||>],
       If[ListQ[Lookup[m12Assoc, "Rules"]], m12Assoc["Rules"], {}]},
      {<||>, {}}];
    {TrueQ[c["TransactionCount"] === 2064], TrueQ[c["ItemCount"] === 18],
     TrueQ[c["RuleCount"] === 20], TrueQ[Length[r] === 20],
     TrueQ[AllTrue[r, #["Consequent"] === {"act"} &]],
     TrueQ[AllTrue[r, TrueQ[#["Lift"] > 1] && TrueQ[0 < #["Support"] <= 1] &&
         TrueQ[0 < #["Confidence"] <= 1] &]],
     TrueQ[OrderedQ[-#["Lift"] & /@ r]]}],
  ConstantArray[True, 7],
  TestID -> "M12-01 M9 association contract on real data"];

(* M12-02: контракт M10: найдено 5 бикластеров; первый (главный) - 105 лет,
   месяцы {1..7, 11, 12}, MSR <= 1, объем 945; флаги Degenerate =
   {False, False, False, True, True}; все MSR числовые *)
VerificationTest[
  Module[{b, f, b1},
    b = If[ListQ[m12BicRaw], m12BicRaw, {}];
    f = (TrueQ[#["MSR"] > 1 || Length[#["Years"]] <= 5 ||
         Length[#["Months"]] <= 3] &) /@ b;
    b1 = If[b === {}, <||>, b[[1]]];
    {TrueQ[Length[b] === 5],
     TrueQ[Length[b1["Years"]] === 105],
     TrueQ[b1["Months"] === {1, 2, 3, 4, 5, 6, 7, 11, 12}],
     TrueQ[b1["MSR"] <= 1], TrueQ[b1["Volume"] === 945],
     TrueQ[f === {False, False, False, True, True}],
     TrueQ[AllTrue[b, NumericQ[#["MSR"]] &]]}],
  ConstantArray[True, 7],
  TestID -> "M12-02 M10 bicluster contract on real data"];

(* M12-03: AssociationTable на реальном состоянии - файлы
   association_rules.md и .csv созданы, функция возвращает их пути; в MD
   все непустые строки начинаются с "|" и их 22 (шапка, разделитель,
   20 правил); CSV через Import - 21 строка по 6 полей; детерминизм -
   FileHash двух вызовов подряд совпадают. Старые файлы удаляются перед
   вызовом. В RED ветка If дает ConstantArray[False, 9] *)
VerificationTest[
  If[! m12Loaded, ConstantArray[False, 9],
   Module[{md, csv, p, h1, h2, lines, csvData},
    md = FileNameJoin[{m12Dir, "association_rules.md"}];
    csv = FileNameJoin[{m12Dir, "association_rules.csv"}];
    Do[If[FileExistsQ[f], DeleteFile[f]], {f, {md, csv}}];
    p = Atl`M8`AssociationTable[m12State, m12Dir];
    h1 = Quiet[{FileHash[md, "SHA256"], FileHash[csv, "SHA256"]}];
    Atl`M8`AssociationTable[m12State, m12Dir];
    h2 = Quiet[{FileHash[md, "SHA256"], FileHash[csv, "SHA256"]}];
    lines = m12Lines[md];
    csvData = Import[csv, "CSV"];
    {TrueQ[FileExistsQ[md]], TrueQ[FileExistsQ[csv]],
     TrueQ[p === {md, csv}],
     TrueQ[AllTrue[lines, StringStartsQ[#, "|"] &]],
     TrueQ[Length[lines] === 22],
     TrueQ[Length[csvData] === 21],
     TrueQ[AllTrue[Length /@ csvData, # === 6 &]],
     TrueQ[FileExistsQ[md] && h1[[1]] === h2[[1]]],
     TrueQ[FileExistsQ[csv] && h1[[2]] === h2[[2]]]}]],
  ConstantArray[True, 9],
  TestID -> "M12-03 AssociationTable artifacts"];

(* M12-04: BiclusterTable на реальном состоянии - файлы biclusters.md и
   .csv созданы, функция возвращает их пути; CSV - 6 строк (шапка и
   5 бикластеров) по 6 полей; в MD 7 строк-таблицы, колонка «Вырожден» -
   только «да» или «нет» (2 и 3), ячейка MSR - число с тремя знаками
   после точки; детерминизм - FileHash двух вызовов подряд совпадают.
   «да»/«нет» - из кодов символов (m12Da, m12Net). В RED ветка If дает
   ConstantArray[False, 11] *)
VerificationTest[
  If[! m12Loaded, ConstantArray[False, 11],
   Module[{md, csv, p, h1, h2, lines, csvData, rows},
    md = FileNameJoin[{m12Dir, "biclusters.md"}];
    csv = FileNameJoin[{m12Dir, "biclusters.csv"}];
    Do[If[FileExistsQ[f], DeleteFile[f]], {f, {md, csv}}];
    p = Atl`M8`BiclusterTable[m12State, m12Dir];
    h1 = Quiet[{FileHash[md, "SHA256"], FileHash[csv, "SHA256"]}];
    Atl`M8`BiclusterTable[m12State, m12Dir];
    h2 = Quiet[{FileHash[md, "SHA256"], FileHash[csv, "SHA256"]}];
    lines = m12Lines[md];
    csvData = Import[csv, "CSV"];
    rows = If[Length[lines] >= 7, lines[[3 ;;]], {}];
    {TrueQ[FileExistsQ[md]], TrueQ[FileExistsQ[csv]],
     TrueQ[p === {md, csv}],
     TrueQ[Length[lines] === 7 && AllTrue[lines, StringStartsQ[#, "|"] &]],
     TrueQ[Length[csvData] === 6 && AllTrue[Length /@ csvData, # === 6 &]],
     TrueQ[Length[rows] === 5],
     TrueQ[Count[rows, _?(StringEndsQ[#, "| " <> m12Da <> " |"] &)] === 2],
     TrueQ[Count[rows, _?(StringEndsQ[#, "| " <> m12Net <> " |"] &)] === 3],
     TrueQ[AllTrue[rows,
       StringContainsQ[#, RegularExpression["\\| \\d+\\.\\d{3} \\|"]] &]],
     TrueQ[FileExistsQ[md] && h1[[1]] === h2[[1]]],
     TrueQ[FileExistsQ[csv] && h1[[2]] === h2[[2]]]}]],
  ConstantArray[True, 11],
  TestID -> "M12-04 BiclusterTable artifacts"];

(* M12-05: BiclusterPlot на реальном состоянии - bicluster_main.png и .svg
   созданы и непусты, функция возвращает список из двух путей. Побайтовую
   идентичность PNG между вызовами не требуем - только существование и
   непустота. В RED ветка If дает ConstantArray[False, 3] *)
VerificationTest[
  If[! m12Loaded, ConstantArray[False, 3],
   Module[{png, svg, p},
    png = FileNameJoin[{m12Dir, "bicluster_main.png"}];
    svg = FileNameJoin[{m12Dir, "bicluster_main.svg"}];
    Do[If[FileExistsQ[f], DeleteFile[f]], {f, {png, svg}}];
    p = Atl`M8`BiclusterPlot[m12State, m12Dir];
    {TrueQ[p === {png, svg}],
     TrueQ[FileExistsQ[png] && FileByteCount[png] > 0],
     TrueQ[FileExistsQ[svg] && FileByteCount[svg] > 0]}]],
  ConstantArray[True, 3],
  TestID -> "M12-05 BiclusterPlot main bicluster"];

(* M12-06: гарды новых функций M8 на пустой ассоциации - сообщение и
   $Failed, сравнение строгое; сообщения глушатся. В RED ветка If дает
   ConstantArray[False, 3] *)
VerificationTest[
  If[! m12Loaded, ConstantArray[False, 3],
   {TrueQ[Quiet[Atl`M8`AssociationTable[<||>, m12Dir]] === $Failed],
    TrueQ[Quiet[Atl`M8`BiclusterTable[<||>, m12Dir]] === $Failed],
    TrueQ[Quiet[Atl`M8`BiclusterPlot[<||>, m12Dir]] === $Failed]}],
  ConstantArray[True, 3],
  TestID -> "M12-06 Missing state keys fail loudly"];

(* M12-07: ExportJSON новых ключей состояния возвращает путь, а не
   $Failed; Import "RawJSON" дает строковые ключи: у Association -
   Counts.RuleCount 20 (2064 транзакций, 18 элементов, 20 правил с
   консеквентом act), у Biclusters - список из 5 записей с флагом
   Degenerate и целыми годами, параметры Delta/MaxCount/MinRows/MinCols
   на месте. В RED проходит: ExportJSON - существующая функция M8 *)
VerificationTest[
  Module[{ja, jb, pa, pb, a, b},
    ja = FileNameJoin[{m12Dir, "association_test.json"}];
    jb = FileNameJoin[{m12Dir, "biclusters_test.json"}];
    pa = Quiet[Atl`M8`ExportJSON[m12State["Association"], ja]];
    pb = Quiet[Atl`M8`ExportJSON[m12State["Biclusters"], jb]];
    a = Quiet[If[FileExistsQ[ja], Import[ja, "RawJSON"], <||>]];
    b = Quiet[If[FileExistsQ[jb], Import[jb, "RawJSON"], <||>]];
    {TrueQ[pa === ja], TrueQ[pb === jb],
     TrueQ[a["Counts"]["RuleCount"] === 20],
     TrueQ[a["Counts"]["TransactionCount"] === 2064 &&
       a["Counts"]["ItemCount"] === 18],
     TrueQ[Length[a["Rules"]] === 20],
     TrueQ[AllTrue[a["Rules"],
       AllTrue[Keys[#], StringQ] && #["Consequent"] === {"act"} &]],
     TrueQ[AllTrue[Keys[a], StringQ]],
     TrueQ[Length[b["Biclusters"]] === 5],
     TrueQ[b["Delta"] === 1 && b["MaxCount"] === 5 &&
       b["MinRows"] === 5 && b["MinCols"] === 3],
     TrueQ[AllTrue[Keys[b], StringQ]],
     TrueQ[AllTrue[b["Biclusters"],
       AllTrue[Keys[#], StringQ] && KeyExistsQ[#, "Degenerate"] &&
         VectorQ[#["Years"], IntegerQ] &]]}],
  ConstantArray[True, 11],
  TestID -> "M12-07 ExportJSON of new state keys"];

(* M12-08: точное содержание на малой синтетике - AssociationTable и
   BiclusterTable на состоянии с двумя правилами известных рациональных
   метрик и одним бикластером: шапка и разделитель MD, форматированные
   ячейки NumberForm (0.5000, 0.6667, 1.3333; MSR 0.500), русское «да»,
   машинные вещественные в CSV, булев флаг проходит через CSV булевым
   значением (штатный Export "CSV" печатает его словом true в нижнем
   регистре, Import возвращает True). Ожидаемые кириллические строки
   собраны из кодов символов (m12HeadA, m12HeadB, m12Da). В RED ветка If
   дает ConstantArray[False, 16] *)
VerificationTest[
  If[! m12Loaded, ConstantArray[False, 16],
   Module[{mdA, csvA, mdB, csvB, linesA, linesB, dA, dB, pA, pB},
    mdA = FileNameJoin[{m12Dir, "association_rules.md"}];
    csvA = FileNameJoin[{m12Dir, "association_rules.csv"}];
    mdB = FileNameJoin[{m12Dir, "biclusters.md"}];
    csvB = FileNameJoin[{m12Dir, "biclusters.csv"}];
    pA = Atl`M8`AssociationTable[m12SynState, m12Dir];
    pB = Atl`M8`BiclusterTable[m12SynState, m12Dir];
    linesA = If[FileExistsQ[mdA], m12Lines[mdA], {}];
    linesB = If[FileExistsQ[mdB], m12Lines[mdB], {}];
    dA = If[FileExistsQ[csvA], Quiet[Import[csvA, "CSV"]], {}];
    dB = If[FileExistsQ[csvB], Quiet[Import[csvB, "CSV"]], {}];
    {TrueQ[pA === {mdA, csvA}],
     TrueQ[Length[linesA] === 4],
     TrueQ[linesA[[1]] === m12HeadA],
     TrueQ[linesA[[2]] === "|---|---|---|---|---|---|"],
     TrueQ[linesA[[3]] === "| 1 | a | act | 0.5000 | 0.6667 | 1.3333 |"],
     TrueQ[linesA[[4]] === "| 2 | a, b | act | 0.2500 | 0.5000 | 1.5000 |"],
     TrueQ[Length[dA] === 3 && AllTrue[Length /@ dA, # === 6 &]],
     TrueQ[dA[[2, 1]] === 1 && dA[[2, 4]] === 0.5 &&
       TrueQ[Abs[dA[[2, 5]] - 2/3] < 10^-5] &&
       TrueQ[Abs[dA[[2, 6]] - 4/3] < 10^-5]],
     TrueQ[dA[[3, 1]] === 2 && dA[[3, 4]] === 0.25 &&
       dA[[3, 5]] === 0.5 && dA[[3, 6]] === 1.5],
     TrueQ[pB === {mdB, csvB}],
     TrueQ[Length[linesB] === 3],
     TrueQ[linesB[[1]] === m12HeadB],
     TrueQ[linesB[[2]] === "|---|---|---|---|---|---|"],
     TrueQ[linesB[[3]] === "| 1 | 2 | 1, 2 | 0.500 | 4 | " <> m12Da <> " |"],
     TrueQ[Length[dB] === 2 && AllTrue[Length /@ dB, # === 6 &] &&
       dB[[2, 1]] === 1 && dB[[2, 2]] === 2 && dB[[2, 4]] === 0.5 &&
       dB[[2, 5]] === 4],
     TrueQ[dB[[2, 6]] === True]}]],
  ConstantArray[True, 16],
  TestID -> "M12-08 Exact table format on synthetic state"];
