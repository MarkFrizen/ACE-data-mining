(* Run.wl :: сквозной прогон конвейера M1–M8 от CSV до артефактов
   раздела 3 плюс описательная ветвь C-3 (ассоциативные правила M9
   и бикластеры M10).
   Запуск из корня проекта в свежем ядре (воспроизводимость — два
   прогона в двух отдельных процессах):
   wolframscript -file Run.wl
   Артефакты: wl/out/env.json, qc.json, lt.json, metrics.json,
   repro.json; 7 рисунков PNG+SVG в sections/figures; 7 таблиц MD+CSV
   в sections/tables; wl/Report.nb. Ветвь C-3 добавляет в wl/out:
   association.json и biclusters.json (пороги, правила, бикластеры),
   таблицы association_rules.md/csv и biclusters.md/csv, рисунок
   bicluster_main.png/svg (главный бикластер). Все JSON кроме lt.json
   пишутся через Atl`M8`ExportJSON: ключи ассоциаций (номера окон, k в
   кривых кластеризации, месяцы в Monthly) приводятся к строкам, без
   чего Export[..., "JSON"] оставляет файл пустым
   (Export::jsonassockeynstr). Перед записью metrics.json прежний
   файл переименовывается в metrics_prev.json (старый metrics_prev
   предварительно удаляется — RenameFile не перезаписывает, а
   устаревший prev замаскировал бы сравнение), после записи нового
   ReproducibilityCheck сравнивает их, результат — в repro.json.
   В состояние после WalkForward добавляются ключи Association и
   Biclusters (описательная ветвь, в метрики прогноза не входит).
   Сбой RunLT, Evaluate или WalkForward (fail-loud и
   $Failed окна), AssociationStudy/FindBiclusters, экспорта
   qc.json/metrics.json/association.json/biclusters.json или
   переименования metrics_prev.json останавливает скрипт с кодом
   возврата 1;
    Print["Done"] печатается только при успехе. Кириллица в этом
    скрипте — только в комментариях: читаемые строки живут в
    пакетах, загружаемых через Get с CharacterEncoding -> "UTF-8".
    Кодировка UTF-8 без BOM, LF. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Atl`M1`Init[];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M5Leakage.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M7Evaluate.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M8Report.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M9Association.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M10Bicluster.wl"}], CharacterEncoding -> "UTF-8"];

(* каталоги артефактов создаются, если их еще нет *)
root = Directory[];
outDir = FileNameJoin[{root, "wl", "out"}];
figDir = FileNameJoin[{root, "sections", "figures"}];
tabDir = FileNameJoin[{root, "sections", "tables"}];
If[! DirectoryQ[outDir], CreateDirectory[outDir]];
If[! DirectoryQ[figDir], CreateDirectory[figDir]];
If[! DirectoryQ[tabDir], CreateDirectory[tabDir]];

(* окружение; конвейер M2–M4 на реальных данных *)
Atl`M8`ExportJSON[Atl`M1`EnvReport[], FileNameJoin[{outDir, "env.json"}]];
state = Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[
    Atl`M3`Preprocess[Atl`M2`Load[FileNameJoin[{root, "atlantic_ace.csv"}]]]]]];

(* структурный КК и описательные статистики; при сбое записи - exit 1 *)
If[Atl`M8`ExportJSON[Join[Atl`M2`StructuralQC[state], state["Stats"]],
    FileNameJoin[{outDir, "qc.json"}]] === $Failed, Exit[1]];

(* протокол утечки; ключ LT добавляется в state ДО Evaluate - иначе
   fail-loud проверка внутри Evaluate не срабатывает: ключ
   "LT" проверяется только при его наличии *)
lt = Atl`M5`RunLT[state];
If[lt === $Failed, Exit[1]];
Atl`M5`ExportLT[lt, FileNameJoin[{outDir, "lt.json"}]];
state = Join[state, <|"LT" -> lt|>];

(* модели и метрики, walk-forward; Evaluate вернёт $Failed, если любая
   запись LT не Pass *)
state = Atl`M7`Evaluate[state];
If[state === $Failed, Exit[1]];
wf = Atl`M7`WalkForward[state];
If[wf === $Failed, Exit[1]];
state = Join[state, <|"WalkForward" -> wf|>];

(* описательная ветвь C-3: ассоциативные правила (M9) и бикластеры (M10).
   Пороги minSupport = 0.05, minConfidence = 0.6 и delta = 1 утверждены
   владельцем 09.12.2026; параметры бикластеризации maxCount = 5,
   minRows = 5, minCols = 3 — значения по умолчанию Atl`M10`FindBiclusters,
   подтвержденные калибровкой. Ветка описательная: описывает структуру
   данных и в метрики прогноза (metrics.json, walk-forward) не входит.
   Каждый бикластер помечается флагом Degenerate — MSR выше порога либо
   размеры не выше минимальных (семантика как в aitool/c3_experiments.wls).
   В состояние добавляются ключи Association и Biclusters; сбой
   AssociationStudy или FindBiclusters останавливает скрипт с кодом
   возврата 1 — до ротации metrics.json, чтобы сбой ветви не разрушал
   пару metrics.json/metrics_prev.json *)
assoc = Atl`M9`AssociationStudy[state, 0.05, 0.6];
If[assoc === $Failed, Exit[1]];
bicRaw = Atl`M10`FindBiclusters[state, 1];
If[bicRaw === $Failed, Exit[1]];
bic = <|"Delta" -> 1, "MaxCount" -> 5, "MinRows" -> 5, "MinCols" -> 3,
  "Biclusters" -> (Append[#, "Degenerate" ->
      TrueQ[#["MSR"] > 1 || Length[#["Years"]] <= 5 ||
        Length[#["Months"]] <= 3]] & /@ bicRaw)|>;
state = Join[state, <|"Association" -> assoc, "Biclusters" -> bic|>];

(* metrics.json с механизмом воспроизводимости: прежний
   metrics.json переименовывается в metrics_prev.json, после записи
   нового файлы сравниваются, результат — в repro.json *)
metricsPath = FileNameJoin[{outDir, "metrics.json"}];
prevPath = FileNameJoin[{outDir, "metrics_prev.json"}];
reproPath = FileNameJoin[{outDir, "repro.json"}];
If[FileExistsQ[prevPath], DeleteFile[prevPath]];
rename = If[FileExistsQ[metricsPath],
   RenameFile[metricsPath, prevPath], prevPath];
If[! TrueQ[rename === prevPath], Exit[1]];

(* без metrics_prev (первый прогон или прогон после сбоя)
   старый repro.json остался бы от предыдущей пары — таблица
   3.9 показала бы устаревшие данные *)
If[! FileExistsQ[prevPath] && FileExistsQ[reproPath],
  DeleteFile[reproPath]];
If[Atl`M8`ExportJSON[
    <|"Metrics" -> state["Metrics"], "Windows" -> wf["Windows"],
     "Mean" -> wf["Mean"], "SD" -> wf["SD"]|>, metricsPath] === $Failed,
  If[FileExistsQ[metricsPath], DeleteFile[metricsPath]];
  Exit[1]];
If[FileExistsQ[prevPath],
  Atl`M8`ExportJSON[Atl`M7`ReproducibilityCheck[prevPath, metricsPath],
    reproPath]];

(* артефакты ветви C-3 в wl/out: JSON с порогами и результатами (сбой
   экспорта останавливает скрипт с кодом возврата 1), таблицы правил и
   бикластеров и рисунок главного бикластера — новыми функциями M8 *)
If[Atl`M8`ExportJSON[
    Join[<|"MinSupport" -> 0.05, "MinConfidence" -> 0.6|>, assoc],
    FileNameJoin[{outDir, "association.json"}]] === $Failed, Exit[1]];
If[Atl`M8`ExportJSON[bic, FileNameJoin[{outDir, "biclusters.json"}]] === $Failed,
  Exit[1]];
Atl`M8`AssociationTable[state, outDir];
Atl`M8`BiclusterTable[state, outDir];
Atl`M8`BiclusterPlot[state, outDir];

(* рисунки, таблицы, интерактивный notebook *)
Atl`M8`Figures[state, figDir];
Atl`M8`ResidualsPlot[state, figDir];
Atl`M8`Tables[state, tabDir];
Atl`M8`ReportNotebook[state, FileNameJoin[{root, "wl", "Report.nb"}]];
Print["Done"];
