(* M8Tests.wlt :: тесты модуля Atl`M8` (рисунки 3.1-3.6 PNG+SVG,
   таблицы 3.1-3.6 и 3.9 MD+CSV, Report.nb с Manipulate - см. ::usage в
   wl/M8Report.wl).
   Публичный символ Notebook переименован в ReportNotebook
   (голое Notebook внутри пакета разрешалось в Atl`M8`Notebook, а не
   System`Notebook - факт Notebook::shdw в прогоне Run.wl).
   Запуск из корня проекта:
   python aitool/wlt_probe.py wl/tests/M8Tests.wlt --timeout 300
   Глобальные переменные имеют префикс m8*, потому что TestReport исполняет
   все .wlt в одном ядре; каждый тест несет TestID. Правило компактного
   Actual: любое вещественное сравнение спрятано за флагом m8Loaded или
   обернуто в TrueQ, Actual в любом состоянии - числа/True/False/короткие
   списки, никогда не state, не Dataset и не модель. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M5Leakage.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M7Evaluate.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M8Report.wl"}], CharacterEncoding -> "UTF-8"];

(* Флаг готовности - по DownValues, потому что TestReport при чтении
   файла заранее создает символы из его текста как пустые, и проверка
   по Names дала бы ложный True *)
m8Loaded = AllTrue[{Atl`M8`Figures, Atl`M8`Tables, Atl`M8`ReportNotebook},
   DownValues[#] =!= {} &];

(* Прогрев ML вне тестов - как в wl/tests/M6RegressionTests.wlt; за
   флагом, потому что в RED Predict/NetTrain не вызываются вовсе *)
If[m8Loaded, TimeSeriesModelFit[TimeSeries[Range[24]], {"AR", 1}]];

(* Фикстуры на реальных данных: полный прогон конвейера до M7, LT и
   walk-forward считаются один раз на файл, каждая - под флагом; в RED
   вместо них Missing["RED"] и пустые списки, тяжелые вызовы не
   вычисляются вовсе *)
m8DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m8State = If[m8Loaded,
   Atl`M7`Evaluate[Atl`M4`Normalize[Atl`M4`Features[Atl`M4`Split[
      Atl`M3`Preprocess[Atl`M2`Load[m8DataFile]]]]]],
   Missing["RED"]];
m8Lt = If[m8Loaded, Atl`M5`RunLT[m8State], Missing["RED"]];
m8Wf = If[m8Loaded, Atl`M7`WalkForward[m8State], Missing["RED"]];
m8State = If[m8Loaded,
   Join[m8State, <|"LT" -> m8Lt, "WalkForward" -> m8Wf|>],
   Missing["RED"]];
m8Dir = FileNameJoin[{$TemporaryDirectory, "atl_m8_test"}];
(* каталог фикстур чистится перед созданием: файлы прошлого GREEN
   маскировали бы регрессию - тесты проверяют FileExistsQ *)
If[DirectoryQ[m8Dir], DeleteDirectory[m8Dir, DeleteContents -> True]];
CreateDirectory[m8Dir];
m8Fig = If[m8Loaded, Atl`M8`Figures[m8State, m8Dir], {}];
m8Tab = If[m8Loaded, Atl`M8`Tables[m8State, m8Dir], {}];
m8Nb = If[m8Loaded, Atl`M8`ReportNotebook[m8State,
    FileNameJoin[{m8Dir, "Report.nb"}]], Missing["RED"]];

(* Фикстура M8-04: из Report.nb берется ячейка Manipulate выбора года,
   из нее - BarChart с двумя рядами (единственный BarChart, у которого
   первый аргумент не голый символ) и вычисляется на управляемых
   данных: 12 подписей месяцев, a и pr - по 12 чисел. Из графики
   берутся подписи месяцев под группами столбцов и число различных
   цветов столбцов. Ожидание в тестах выведено руками. За флагом: в RED
   вместо фикстур Missing["RED"] *)
(* управляемые данные для второй диаграммы: k = 2, три профиля по 12
   месяцев с вершиной 134 - автоматический диапазон ListLinePlot считает
   такие вершины выбросами и обрезает; ключ Profiles - целое k *)
m8ProfData = <|"ElbowK" -> 2,
   "Profiles" -> <|2 -> <|1 -> {1, 1, 1, 1, 1, 2, 5, 12, 15, 6, 3, 1},
       2 -> {1, 0, 0, 0, 1, 3, 8, 45, 80, 28, 7, 1},
       3 -> {0, 0, 0, 0, 0, 1, 2, 12, 134, 30, 9, 2}|>|>|>;
m8ProfTop = Missing["RED"];
m8NbMonths = Table["m" <> IntegerString[k, 10, 2], {k, 12}];
m8NbLabels = Missing["RED"];
m8NbColors = Missing["RED"];
If[m8Loaded && StringQ[m8Nb] && FileExistsQ[m8Nb],
  Module[{s, cells, manip, bc, g, manip2, llp, g2, rng},
    s = Quiet@Check[ToExpression[ReadString[File[m8Nb]], InputForm, Hold], $Failed];
    cells = If[s === $Failed, {},
      Cases[s, Cell[str_String, "Input", ___] :> str, Infinity]];
    manip = SelectFirst[cells, StringStartsQ[StringTrim[#], "Manipulate["] &];
    bc = If[StringQ[manip],
      Cases[ToExpression[manip, InputForm, HoldComplete],
        b : HoldPattern[BarChart[Except[_Symbol], ___]] :> Hold[b], Infinity], {}];
    g = If[Length[bc] === 1,
      Block[{months = m8NbMonths, a = {0, 0, 0, 0, 0, 0, 2, 11, 74, 2, 9, 0},
        pr = {1, -1, -3, -3, 3, 5, 10, 18, 19, 32, 5, 1}, year = 1971},
       ReleaseHold[First[bc]]], Missing["RED"]];
    If[MissingQ[g], m8NbLabels = g; m8NbColors = g,
      m8NbLabels = Select[Cases[g, Text[e_String, _, ___] :> e, Infinity],
        MemberQ[m8NbMonths, #] &];
      m8NbColors = DeleteDuplicates@Cases[g, c_RGBColor :> c, Infinity]];
    (* вторая диаграмма - средние профили кластеров: из нее берется
       ListLinePlot и вычисляется на m8ProfData; верх диапазона по y *)
    manip2 = SelectFirst[cells,
      StringStartsQ[StringTrim[#], "Manipulate["] && StringContainsQ[#, "ListLinePlot["] &];
    llp = If[StringQ[manip2],
      Cases[ToExpression[manip2, InputForm, HoldComplete],
        q : HoldPattern[ListLinePlot[___]] :> Hold[q], Infinity], {}];
    g2 = If[Length[llp] === 1,
      Quiet[Block[{atlData = m8ProfData, k = 2}, ReleaseHold[First[llp]]]],
      Missing["RED"]];
    rng = If[MissingQ[g2], Missing["RED"], PlotRange /. AbsoluteOptions[g2, PlotRange]];
    m8ProfTop = If[ListQ[rng] && Length[rng] === 2, Last[N[rng[[2]]]], Missing["RED"]]]];

(* M8-01: шесть рисунков 3.1-3.6 в PNG и SVG (12 файлов с точными
   именами), каждый PNG больше 1000 байт; Figures возвращает 12 путей.
   В RED ветка If дает ConstantArray[False, 19] *)
VerificationTest[
  If[! m8Loaded, ConstantArray[False, 19],
   Module[{names, files},
    names = {"3.1_forecast_test", "3.2_confusion_k1", "3.3_confusion_k2",
      "3.4_elbow", "3.5_cluster_profiles", "3.6_wf_metrics"};
    files = Flatten[
      Table[FileNameJoin[{m8Dir, name <> ext}],
        {name, names}, {ext, {".png", ".svg"}}]];
    Join[
     {TrueQ[Length[m8Fig] === 12]},
     TrueQ /@ (FileExistsQ /@ files),
     TrueQ[# > 1000] & /@ (FileByteCount /@
        Select[files, StringEndsQ[#, ".png"] &])]]],
  ConstantArray[True, 19],
  TestID -> "M8-01 Six figures in PNG and SVG"];

(* M8-02: семь таблиц 3.1-3.6 и 3.9 в MD и CSV (14 файлов с точными
   именами); каждый MD не содержит незаполненных ячеек (подстроки
   Missing[ и Failed); CSV таблицы 3.4_metrics_regression содержит
   строку RMSE; ExportJSON на точных числах (1/3, Sqrt[2], корень
   StandardDeviation) и целом 624 дает непустой файл, машинные
   вещественные и ЦЕЛОЕ 624 при импорте; каждый MD свободен и от
   следов невычисленных обращений к ассоциациям (стрелки правил
   " -> " и хвосты "}[" - факт поломки таблицы 3.9).
   Факт диагностики: Import[..., "JSON"]
   в WL 15.0.1 возвращает список правил, а не ассоциацию, поэтому
   ожидание - список правил с машинными числами и строковыми ключами.
   В RED ветка If дает ConstantArray[False, 30] *)
VerificationTest[
  If[! m8Loaded, ConstantArray[False, 30],
   Module[{names, files, mdFiles, csv},
    names = {"3.1_qc_passport", "3.2_lt_protocol",
      "3.3_metrics_classification", "3.4_metrics_regression",
      "3.5_clusters", "3.6_wf_metrics", "3.9_reproducibility"};
    files = Flatten[
      Table[FileNameJoin[{m8Dir, name <> ext}],
        {name, names}, {ext, {".md", ".csv"}}]];
    mdFiles = Select[files, StringEndsQ[#, ".md"] &];
    csv = FileNameJoin[{m8Dir, "3.4_metrics_regression.csv"}];
    Join[
     TrueQ /@ (FileExistsQ /@ files),
     TrueQ[StringFreeQ[ReadString[File[#]], {"Missing[", "Failed"}]] & /@ mdFiles,
     TrueQ[StringFreeQ[ReadString[File[#]], {" -> ", "}["}]] & /@ mdFiles,
     {TrueQ[StringContainsQ[ReadString[File[csv]], "RMSE"]]},
     {TrueQ[Module[{jp, jr},
        jp = FileNameJoin[{$TemporaryDirectory, "atl_m8_fix2_probe.json"}];
        Atl`M8`ExportJSON[<|"a" -> 1/3, "b" -> Sqrt[2], "n" -> 624,
           "c" -> <|1 -> StandardDeviation[{1/2, 1/3, 1/4}]|>|>, jp];
        jr = Import[jp, "JSON"];
        FileByteCount[jp] > 0 &&
         jr === {"a" -> 0.3333333333333333, "b" -> N[Sqrt[2]], "n" -> 624,
           "c" -> {"1" -> N[StandardDeviation[{1/2, 1/3, 1/4}]]}}]]}]]],
  ConstantArray[True, 30],
  TestID -> "M8-02 Seven tables in MD and CSV"];

(* M8-03: Report.nb существует, содержит ячейку Manipulate и ячейки
   типов Title и Input и не содержит символ пакета Atl`M8`Notebook -
   след ошибки затенения System`Notebook внутри пакета (Report.nb
   был не тетрадью, а одной невычисленной формой). В RED ветка If
   дает False *)
VerificationTest[
  If[! m8Loaded, False,
   Module[{s},
    s = If[FileExistsQ[m8Nb], ReadString[File[m8Nb]], ""];
    TrueQ[FileExistsQ[m8Nb] && StringContainsQ[s, "Manipulate"] &&
      StringFreeQ[s, "M8`Notebook"] &&
      StringContainsQ[s, "\"Title\""] &&
      StringContainsQ[s, "\"Input\""]]]],
  True,
  TestID -> "M8-03 Notebook has a Manipulate cell"];

(* M8-04: в Report.nb диаграмма "наблюдение + прогноз" группирует
   столбцы по месяцам: на управляемых данных под группами стоят ровно
   12 подписей месяцев. Дефект 07.12.2026: BarChart[{a, pr}] рисовал
   две группы по рядам, подписи месяцев уезжали на группы (оставались
   только "Янв" и "Фев"). В RED ветка If дает False *)
VerificationTest[
  If[! m8Loaded, False, TrueQ[m8NbLabels === m8NbMonths]],
  True,
  TestID -> "M8-04 Monthly chart groups bars by month"];

(* M8-05: столбцы диаграммы "наблюдение + прогноз" раскрашены по
   ряду - 2 цвета, и легенда "Наблюдение"/"Регрессия (МНК)" метит
   ряды. Дефект 07.12.2026: цвет шел по позиции в группе, 12 цветов,
   легенда метила январский и февральский столбец. В RED False *)
VerificationTest[
  If[! m8Loaded, False, TrueQ[Length[m8NbColors] === 2]],
  True,
  TestID -> "M8-05 Monthly chart colors bars by series"];

(* M8-06: диаграмма средних профилей кластеров показывает все значения
   профилей: верх диапазона по y не ниже максимума данных (на
   управляемых данных 134). Дефект 07.12.2026: PlotRange -> Automatic
   по умолчанию отбрасывает выбросы - при k = 8 вершина 134.3
   обрезалась до 44.5. В RED ветка If дает False *)
VerificationTest[
  If[! m8Loaded, False, TrueQ[m8ProfTop >= 134]],
  True,
  TestID -> "M8-06 Cluster profiles are not clipped"];
