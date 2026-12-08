(* Perf.wl :: хронометраж операций конвейера M2–M6.
   Логика хронометража — в Atl`M8`PerfMeasure[sizes, repeats] (раньше
   замеры жили в этом скрипте и рассинхро-
   низировали целочисленные ключи n, из-за чего LinearModelFit получал
   Missing и perf.json оставался пустым; теперь замеры тестируются
   пробником в M11-06). Скрипт вызывает PerfMeasure на префиксах
   n из {252, 516, 1032, 2064} с тремя повторами и пишет артефакты:
   wl/out/perf.json (через Atl`M8`ExportJSON), рисунок 3.7_perf_time_
   vs_n в sections/figures (Atl`M8`PerfPlot), таблица 3.7_perf в
   sections/tables (Atl`M8`PerfTable). Временные CSV создает и удаляет
   сама PerfMeasure — в $TemporaryDirectory, не в репо. Запуск из корня
   проекта в свежем ядре:
   wolframscript -file wl/Perf.wl
   Кириллица в этом скрипте — только в комментариях: читаемые строки
   живут в пакетах. Кодировка UTF-8 без BOM, переводы строк LF. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Atl`M1`Init[];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M5Leakage.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M7Evaluate.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M8Report.wl"}], CharacterEncoding -> "UTF-8"];

(* прогрев ML вне хронометража: PerfMeasure замеряет Classify (K1),
   МНК-регрессию и FindClusters (KMeans) — их первые вызовы грузят
   ML-подсистему здесь, а не в замерах *)
SeedRandom[Atl`M1`Seed];
Classify[Thread[Range[40] -> Mod[Range[40], 2]]];
Predict[Thread[Range[40] -> Range[40]^2]];
FindClusters[RandomReal[1, {40, 2}], 2, Method -> "KMeans",
  DistanceFunction -> SquaredEuclideanDistance, RandomSeeding -> Atl`M1`Seed];

perf = Atl`M8`PerfMeasure[{252, 516, 1032, 2064}, 3];
If[perf === $Failed, Exit[1]];

outDir = FileNameJoin[{Directory[], "wl", "out"}];
If[! DirectoryQ[outDir], CreateDirectory[outDir]];
figDir = FileNameJoin[{Directory[], "sections", "figures"}];
tabDir = FileNameJoin[{Directory[], "sections", "tables"}];
If[! DirectoryQ[figDir], CreateDirectory[figDir]];
If[! DirectoryQ[tabDir], CreateDirectory[tabDir]];

perfPath = FileNameJoin[{outDir, "perf.json"}];
If[Atl`M8`ExportJSON[perf, perfPath] === $Failed,
  (* частично записанный/пустой perf.json не должен
     оставаться после сбоя *)
  If[FileExistsQ[perfPath], DeleteFile[perfPath]];
  Exit[1]];
Atl`M8`PerfPlot[perf, figDir];
Atl`M8`PerfTable[perf, tabDir];

Print["Done"];
