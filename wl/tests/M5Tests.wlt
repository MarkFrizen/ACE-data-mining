(* M5Tests.wlt :: тесты модуля Atl`M5` - протокол контроля утечки LT-01...LT-08
   (Atl`M5`RunLT) и экспорт протокола (Atl`M5`ExportLT).
   До реализации модуля все тесты обязаны падать (Get::noopen на
   M5Leakage.wl, невычисленные символы Atl`M5`); тестов, проходящих без М5,
   быть не должно, поэтому тесты модуля идут через выход Atl`M5`RunLT
   (протокол) или Atl`M5`ExportLT (экспорт протокола в JSON:
   M5-16, M5-17, M5-18).
   Запуск через TestReport из корня проекта (свежее ядро, cwd = корень проекта).
   Глобальные переменные имеют префикс m5*, потому что TestReport исполняет все
   .wlt в одном ядре; каждый тест несет TestID, чтобы сбои были адресуемыми при
   прогоне каталога.
   Кириллица в строковых литералах .wlt запрещена: слова русских текстов
   ::usage и ::message задаются кодовыми точками через FromCharacterCode;
   пакеты грузятся с CharacterEncoding -> "UTF-8".
   Факты WL 15.0.1: EventSeries не экстраполирует (вне области Missing), а
   TimeSeries вне области держит последнее значение - эта подмена использована
   в тесте утечки LT-05; VerificationTest сравнивает строго (как SameQ), любые
   допуски оформляются булевыми выражениями внутри теста.
   RED-безопасность: при отсутствии M5Leakage.wl
   флаг m5Ready равен False, тела всех тестов не вычисляются, и Actual
   остается сентинелом Missing["NotAvailable"], который заведомо отличается
   от любого ожидаемого значения; в RED нет ни сообщений внутри тестов,
   ни обращений к файловой системе, и дерево вычислений остается компактным.
   Файл с синтаксической ошибкой Get возвращает Null, а не $Failed, и не
   выполняет EndPackage[], поэтому m5Ready проверяет контекст Atl`M5` в
   $ContextPath и непустые DownValues публичных функций, а не только Get.
   Семантика LT-03/LT-08: канонические признаки f
   пересобираются из исходного Raw через Atl`M4`Features; LT-03 - инвариант
   реализации M4 (пересборка f2 по возмущенному Raw против канонических f,
   сдвиги ace + 10^6 и hd + 2*10^6) и действенность возмущения, LT-08 -
   белый список предикторов и совпадение state с каноническими признаками
   (сравнение с f, включая цели); RowsTested - общие контрольные строки. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
(* Пятый Get защищен: несуществующий файл дает Get::noopen и возвращает
   $Failed; файл с синтаксической ошибкой дает Null и не выполняет
   EndPackage[] (BeginPackage уже добавляет контекст в $Packages), поэтому
   результат Get сам по себе ненадежен. Признак полной загрузки - контекст
   Atl`M5` в $ContextPath (его ставит только EndPackage[]) плюс непустые
   DownValues обоих публичных функций. Флаг m5Ready отключает
   вычисление тел тестов в RED, чтобы state не попадал в невычисленные
   выражения и сообщения; конъюнкты упорядочены так, что при False левой
   части правые не вычисляются и пустые символы не создаются. *)
m5Loaded = Get[FileNameJoin[{Directory[], "wl", "M5Leakage.wl"}], CharacterEncoding -> "UTF-8"];
m5Ready = TrueQ[m5Loaded =!= $Failed && MemberQ[$ContextPath, "Atl`M5`"] && Length[DownValues[Atl`M5`RunLT]] > 0 && Length[DownValues[Atl`M5`ExportLT]] > 0];

(* Фикстуры: полный state реальных данных и контрольный state на 36 строк
   строятся один раз; протоколы LT по ним считаются по одному разу и
   переиспользуются, но только при m5Ready (без пакета
   вызовы RunLT не выполняются). Мутированные состояния строятся копированием
   (Join, Normal + Dataset); общие фикстуры не меняются. *)
m5DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
Atl`M1`Init[];
m5Real = Atl`M4`Normalize[
   Atl`M4`Features[
    Atl`M4`Split[Atl`M3`Preprocess[Atl`M2`Load[m5DataFile]]]]];
m5Raw36 = Table[{{2020 + Quotient[t - 1, 12], Mod[t - 1, 12] + 1, 1}, N[t],
    2. N[t]}, {t, 36}];
m5S36 = Atl`M4`Normalize[
   Atl`M4`Features[
    Atl`M4`Split[Atl`M3`Preprocess[<|"Raw" -> m5Raw36|>], 2021]]];
(* страховка: протокол-фикстура обязана остаться сентинелом, если RunLT
   по любой причине не вернул ассоциацию *)
m5LT36 = Module[{r = If[m5Ready, Atl`M5`RunLT[m5S36], Missing["NotAvailable"]]},
   If[AssociationQ[r], r, Missing["NotAvailable"]]];
m5LTReal = Module[{r = If[m5Ready, Atl`M5`RunLT[m5Real], Missing["NotAvailable"]]},
   If[AssociationQ[r], r, Missing["NotAvailable"]]];

(* строки набора Features как простой список ассоциаций *)
m5FeatRows[st_] := Normal[st["Features"]];

(* Каждый первый аргумент VerificationTest обернут If[! m5Ready, сентинел,
   тело]: If не вычисляет ветку тела, пока m5Ready не True, поэтому в RED
   тело остается невычисленным и Actual есть сентинел - ConstantArray[
   Missing["NotAvailable"], n] для списочного ожидания длины n и
   Missing["NotAvailable"] для скалярного. Замена на ConstantArray[False, n]
   запрещена: в ожиданиях тестов утечек/мутаций есть False (например
   {False, {"hd"}}), и такая замена дала бы вакуумный Success в RED. *)

(* Группа A: LT-05 - экстраполяция ts[t] вне области выявляется и запрещается:
   EventSeries отвечает Missing за последней датой и до первой, внутри области
   дает число; подмена ряда на TimeSeries (держит последнее значение) обязана
   дать NumericOutOfDomain > 0 и Pass -> False. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 19],
  Module[{ev = m5LT36["LT-05"]["Evidence"]},
    Join[{m5LT36["LT-05"]["Pass"]},
     Flatten[Table[
       With[{s = ev["Series"][ser]},
        {s["FirstDate"] === {2020, 1, 1},
         s["LastDate"] === {2022, 12, 1},
         s["AfterLast"] === "Missing",
         s["AfterLastList"] === "Missing",
         s["FarAfterLast"] === "Missing",
         s["BeforeFirst"] === "Missing",
         s["InDomainFirst"] === "Number",
         s["InDomainLast"] === "Number"}],
       {ser, {"TSAce", "TSHD"}}]],
     {ev["NumericOutOfDomain"], ev["OtherOutOfDomain"]}]]],
  Join[{True}, ConstantArray[True, 16], {0, 0}],
  TestID -> "LT-05 EventSeries out of domain S36"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 19],
  Module[{ev = m5LTReal["LT-05"]["Evidence"]},
    Join[{m5LTReal["LT-05"]["Pass"]},
     Flatten[Table[
       With[{s = ev["Series"][ser]},
        {s["FirstDate"] === {1851, 1, 1},
         s["LastDate"] === {2022, 12, 1},
         s["AfterLast"] === "Missing",
         s["AfterLastList"] === "Missing",
         s["FarAfterLast"] === "Missing",
         s["BeforeFirst"] === "Missing",
         s["InDomainFirst"] === "Number",
         s["InDomainLast"] === "Number"}],
       {ser, {"TSAce", "TSHD"}}]],
     {ev["NumericOutOfDomain"], ev["OtherOutOfDomain"]}]]],
  Join[{True}, ConstantArray[True, 16], {0, 0}],
  TestID -> "LT-05 EventSeries out of domain real"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  Module[{bad = Join[m5S36, <|"TSAce" ->
        TimeSeries[Thread[{DateObject /@ m5Raw36[[All, 1]],
           m5Raw36[[All, 2]]}]]|>], lt},
    lt = Atl`M5`RunLT[bad]["LT-05"];
    (* компаратор обязателен: Pass -> False - верный исход, поэтому
       в списке сравнивается булево, а не сам Pass *)
    {lt["Pass"] === False,
     lt["Evidence"]["NumericOutOfDomain"] > 0,
     lt["Evidence"]["Series"]["TSAce"]["AfterLast"] === "Number"}]],
  ConstantArray[True, 3],
  TestID -> "LT-05 TimeSeries hold leaks after last"];

(* Группа B: LT-08 - одновременные HD(t) и функции ACE(t) для цели ACE(t)
   запрещены: предикторы обязаны совпасть с белым списком М5 как множество,
   а сам state - с каноническими признаками f из исходного Raw (сравнение
   по контрольным строкам RowsTested, включая цели); LT-03 при этом проверяет
   только инвариант реализации M4 и действенность возмущения - ручные правки
   state она не видит и на них не реагирует. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 6],
  With[{e = m5LT36["LT-08"]},
    {e["Pass"], e["Evidence"]["Predictors"], e["Evidence"]["Targets"],
     e["Evidence"]["UnexpectedColumns"], e["Evidence"]["Mismatches"],
     e["Evidence"]["RowsTested"]}]],
  {True,
   {"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1", "hd_lag12",
    "roll_mean_3", "cum_season", "month_sin", "month_cos"},
   {"ace", "act"}, {}, 0, {1, 2, 9, 13, 18, 21, 24, 25, 27, 33, 36}},
  TestID -> "LT-08 predictor whitelist S36"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 4],
  With[{e = m5LTReal["LT-08"]},
    {e["Pass"], e["Evidence"]["UnexpectedColumns"],
     e["Evidence"]["Mismatches"], e["Evidence"]["RowsTested"]}]],
  {True, {}, 0, {1, 2, 13, 516, 1032, 1437, 1440, 1441, 1449, 1548, 2064}},
  TestID -> "LT-08 predictor whitelist real"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{rows = m5FeatRows[m5S36], bad, lt},
    bad = Join[m5S36, <|"Features" -> Dataset[MapIndexed[
         Join[#1, <|"hd" -> m5Raw36[[First[#2], 3]]|>] &, rows]]|>];
    lt = Atl`M5`RunLT[bad]["LT-08"];
    {lt["Pass"], lt["Evidence"]["UnexpectedColumns"]}]],
  {False, {"hd"}},
  TestID -> "LT-08 simultaneous hd column detected"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  Module[{rows = m5FeatRows[m5S36], bad, lt},
    bad = Join[m5S36, <|"Features" -> Dataset[MapIndexed[
         With[{t = First[#2]},
          If[t >= 3,
           ReplacePart[#1, "roll_mean_3" -> Mean[m5Raw36[[t - 2 ;; t, 2]]]],
           ReplacePart[#1, "roll_mean_3" -> Missing["NotAvailable"]]]] &,
         rows]]|>];
    lt = Atl`M5`RunLT[bad];
    {lt["LT-08"]["Pass"], lt["LT-02"]["Pass"], lt["LT-03"]["Pass"]}]],
  {False, False, True},
  TestID -> "LT-08 centered ace window detected"];

(* Возмущение только цели (ace + 10^6 в каждой строке, предикторы не тронуты):
   канонические признаки f не меняются, а state расходится с ними по цели -
   LT-08 обязан дать Mismatches > 0 и Pass -> False. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  Module[{rows = m5FeatRows[m5S36], bad, lt},
    bad = Join[m5S36, <|"Features" -> Dataset[
        Map[ReplacePart[#1, "ace" -> #1["ace"] + 10^6] &, rows]]|>];
    lt = Atl`M5`RunLT[bad];
    {lt["LT-08"]["Pass"], lt["LT-03"]["Pass"],
     lt["LT-08"]["Evidence"]["Mismatches"] > 0}]],
  {False, True, True},
  TestID -> "LT-08 non-canonical target detected"];

(* Кумулятивная сумма сезона, завязанная на месяц (сезонная утечка) на
   реальных данных: строки месяцев 7-11 (месяц = Mod[t - 1, 12] + 1, ряд
   начинается с 1851-01) получают cum_season += ace этой строки; LT-06
   пересчитывает независимо и дает False, LT-08 расходится с каноническими
   признаками и дает False, LT-03 (реализация M4 не менялась) - True. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  Module[{rows = m5FeatRows[m5Real], bad, lt},
    bad = Join[m5Real, <|"Features" -> Dataset[MapIndexed[
         With[{t = First[#2]},
          If[MemberQ[Range[7, 11], Mod[t - 1, 12] + 1],
           ReplacePart[#1,
            "cum_season" -> #1["cum_season"] + #1["ace"]],
           #1]] &, rows]]|>];
    lt = Atl`M5`RunLT[bad];
    {lt["LT-08"]["Pass"], lt["LT-06"]["Pass"], lt["LT-03"]["Pass"]}]],
  {False, False, True},
  TestID -> "LT-08 season-conditioned leak on real data"];

(* Одновременный hd под именем лага: hd_lag1(t) := hd(t) - и LT-01
   (несоответствие формуле лага), и LT-08 (не-каноничность) обязаны дать
   False, LT-03 (реализация M4 не менялась) - True. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  Module[{rows = m5FeatRows[m5S36], bad, lt},
    bad = Join[m5S36, <|"Features" -> Dataset[MapIndexed[
         ReplacePart[#1, "hd_lag1" -> m5Raw36[[First[#2], 3]]] &,
         rows]]|>];
    lt = Atl`M5`RunLT[bad];
    {lt["LT-01"]["Pass"], lt["LT-08"]["Pass"], lt["LT-03"]["Pass"]}]],
  {False, False, True},
  TestID -> "LT-08 hd under lag name detected"];

(* Разностный признак ace - hd, внесенный вручную в month_cos, ловится
   каноническим сравнением state с f (LT-08 -> False, Mismatches > 0);
   LT-03 -> True, так как реализация M4 не менялась. Разные сдвиги ace и hd
   при возмущении Raw (в пересборке f2) нужны инварианту LT-03, чтобы
   разности вида ace - hd не сокращались при регрессии самого M4. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  Module[{rows = m5FeatRows[m5S36], bad, lt},
    bad = Join[m5S36, <|"Features" -> Dataset[MapIndexed[
         ReplacePart[#1,
           "month_cos" -> #1["ace"] - m5Raw36[[First[#2], 3]]] &,
         rows]]|>];
    lt = Atl`M5`RunLT[bad];
    {lt["LT-08"]["Pass"], lt["LT-03"]["Pass"],
     lt["LT-08"]["Evidence"]["Mismatches"] > 0}]],
  {False, True, True},
  TestID -> "LT-08 difference feature not hidden by shifts"];

(* Группа C: структура протокола - ровно 8 ключей LT-01...LT-08 по порядку,
   у каждой записи ключи ID, Pass, Evidence в этом порядке, Evidence
   экспортируется в JSON без потерь, все записи контрольных state проходят. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  {Keys[m5LT36], Keys[m5LTReal]}],
  ConstantArray[{"LT-01", "LT-02", "LT-03", "LT-04", "LT-05", "LT-06",
    "LT-07", "LT-08"}, 2],
  TestID -> "M5-01 protocol keys order"];

(* Проверка через Function-отображения, а не вложенный Table: внутренний
   Table вычислялся символьно до подстановки ltK (Keys::invrl, Table::iterb). *)
VerificationTest[
  If[! m5Ready, Missing["NotAvailable"],
  And @@ Flatten[Function[lt,
     Function[k, With[{e = lt[k]},
       {Keys[e] === {"ID", "Pass", "Evidence"},
        e["ID"] === k,
        MatchQ[e["Pass"], True | False],
        AssociationQ[e["Evidence"]],
        AllTrue[Keys[e["Evidence"]], StringQ],
        StringQ[ExportString[e["Evidence"], "JSON"]]}]] /@ Keys[lt]] /@
    {m5LT36, m5LTReal}]],
  True,
  TestID -> "M5-02 entry structure and JSON evidence"];

VerificationTest[
  If[! m5Ready, Missing["NotAvailable"],
  AllTrue[Values[m5LT36], #["Pass"] &]],
  True,
  TestID -> "M5-03 all records pass S36"];

VerificationTest[
  If[! m5Ready, Missing["NotAvailable"],
  AllTrue[Values[m5LTReal], #["Pass"] &]],
  True,
  TestID -> "M5-04 all records pass real"];

(* Группа D: содержимое Evidence - контрольный state с заранее известными
   числами и реальные данные с закрепленными счетчиками. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 4],
  With[{e = m5LT36["LT-01"]["Evidence"]},
    {e["Columns"], e["RowsChecked"], e["MissingChecked"], e["Mismatches"]}]],
  {{"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1", "hd_lag12"},
   185, 31, 0},
  TestID -> "M5-05 LT-01 evidence S36"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 4],
  With[{e = m5LT36["LT-02"]["Evidence"]},
    {e["Column"], e["RowsChecked"], e["MissingChecked"], e["Mismatches"]}]],
  {"roll_mean_3", 33, 3, 0},
  TestID -> "M5-06 LT-02 evidence S36"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  With[{e = m5LT36["LT-03"]["Evidence"]},
    {e["Mismatches"], e["RowsTested"], e["ColumnsTested"]}]],
  {0, {1, 2, 9, 13, 18, 21, 24, 25, 27, 33, 36},
   {"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1", "hd_lag12",
    "roll_mean_3", "cum_season", "month_sin", "month_cos"}},
  TestID -> "M5-07 LT-03 evidence S36"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 5],
  With[{e = m5LT36["LT-04"]["Evidence"]},
    {e["Method"], e["ColumnsChecked"], e["ParamMismatches"],
     e["TestCellsChecked"], e["TestCellsAboveOne"] > 0}]],
  {"MinMax", 10, 0, 120, True},
  TestID -> "M5-08 LT-04 evidence S36"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  With[{e = m5LT36["LT-06"]["Evidence"]},
    {e["Column"], e["RowsChecked"], e["Mismatches"]}]],
  {"cum_season", 36, 0},
  TestID -> "M5-09 LT-06 evidence S36"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 5],
  With[{e = m5LT36["LT-07"]["Evidence"]},
    {e["Boundary"], e["TrainRows"], e["TestRows"], e["LastTrainDate"],
     e["FirstTestDate"]}]],
  {2021, 24, 12, {2021, 12, 1}, {2022, 1, 1}},
  TestID -> "M5-10 LT-07 evidence S36"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 12],
  {m5LTReal["LT-07"]["Evidence"]["Boundary"],
   m5LTReal["LT-07"]["Evidence"]["TrainRows"],
   m5LTReal["LT-07"]["Evidence"]["TestRows"],
   m5LTReal["LT-07"]["Evidence"]["LastTrainDate"],
   m5LTReal["LT-07"]["Evidence"]["FirstTestDate"],
   m5LTReal["LT-01"]["Evidence"]["RowsChecked"],
   m5LTReal["LT-01"]["Evidence"]["MissingChecked"],
   m5LTReal["LT-02"]["Evidence"]["RowsChecked"],
   m5LTReal["LT-06"]["Evidence"]["RowsChecked"],
   m5LTReal["LT-04"]["Evidence"]["TestCellsChecked"],
   m5LTReal["LT-04"]["Evidence"]["TestCellsAboveOne"] > 0,
   m5LTReal["LT-04"]["Evidence"]["ParamMismatches"]}],
  {1970, 1440, 624, {1970, 12, 1}, {1971, 1, 1}, 12353, 31, 2061, 2064,
   6240, True, 0},
  TestID -> "M5-11 evidence numbers real data"];

(* Группа E: мутации контрольного state - целевая запись протокола обязана
   перейти в Pass -> False; состояния строятся копированием. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{rows = m5FeatRows[m5S36], bad, lt},
    bad = Join[m5S36, <|"Features" -> Dataset[MapIndexed[
         With[{t = First[#2]},
          ReplacePart[#1, "ace_lag1" ->
            If[t >= 3, m5Raw36[[t - 2, 2]], Missing["NotAvailable"]]]] &,
         rows]]|>];
    lt = Atl`M5`RunLT[bad]["LT-01"];
    {lt["Pass"], lt["Evidence"]["Mismatches"] > 0}]],
  {False, True},
  TestID -> "M5-12 LT-01 shifted lag mutation"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{rows = m5FeatRows[m5S36],
      cols = {"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1",
        "hd_lag12", "roll_mean_3", "cum_season", "month_sin", "month_cos"},
      bad, lt},
    bad = Join[m5S36, <|"NormParams" -> <|"Method" -> "MinMax",
        "Features" -> AssociationThread[cols,
          Table[With[{v = DeleteMissing[rows[[All, c]]]},
            <|"Min" -> Min[v], "Max" -> Max[v]|>], {c, cols}]]|>|>];
    lt = Atl`M5`RunLT[bad]["LT-04"];
    {lt["Pass"], lt["Evidence"]["ParamMismatches"] > 0}]],
  {False, True},
  TestID -> "M5-13 LT-04 full-sample params mutation"];

(* Применение параметров к TestNorm: каждый из 10
   предикторов заменен на нормированное значение TestNorm, деленное на Max
   не-Missing значений столбца по всем 36 строкам (Missing остается Missing);
   NormParams не тронут - ParamMismatches = 0, но CellMismatches > 0 и
   Pass -> False. ReplaceAll не заменяет значения ассоциации по ключам
   (мутация была бы no-op), поэтому tnRows строится через ReplacePart
   по ключам. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  Module[{rows = m5FeatRows[m5S36],
      cols = {"ace_lag1", "ace_lag2", "ace_lag3", "ace_lag12", "hd_lag1",
        "hd_lag12", "roll_mean_3", "cum_season", "month_sin", "month_cos"},
      maxAll, tnRows, m5Rescaled, bad, lt},
    maxAll = Association[# -> Max[DeleteMissing[rows[[All, #]]]] & /@ cols];
    m5Rescaled[row_] := ReplacePart[row,
       Map[(# -> If[MissingQ[row[#]], row[#], row[#]/maxAll[#]]) &, cols]];
    tnRows = Map[m5Rescaled, Normal[m5S36["TestNorm"]]];
    bad = Join[m5S36, <|"TestNorm" -> Dataset[tnRows]|>];
    lt = Atl`M5`RunLT[bad]["LT-04"];
    {lt["Pass"] === False, lt["Evidence"]["CellMismatches"] > 0,
     lt["Evidence"]["ParamMismatches"]}]],
  {True, True, 0},
  TestID -> "LT-04 rescaled TestNorm detected"];

(* Пустой NormParams: метод не распознан - Pass -> False
   и MethodKnown -> False. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{bad = Join[m5S36, <|"NormParams" -> <||>|>], lt},
    lt = Atl`M5`RunLT[bad]["LT-04"];
    {lt["Pass"] === False, lt["Evidence"]["MethodKnown"]}]],
  {True, False},
  TestID -> "LT-04 empty NormParams rejected"];

(* Неизвестный метод: "Robust" вне {MinMax, Standardize} -
   Pass -> False и MethodKnown -> False. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{bad = Join[m5S36, <|"NormParams" ->
       <|"Method" -> "Robust", "Features" -> <||>|>|>], lt},
    lt = Atl`M5`RunLT[bad]["LT-04"];
    {lt["Pass"] === False, lt["Evidence"]["MethodKnown"]}]],
  {True, False},
  TestID -> "LT-04 unknown method rejected"];

VerificationTest[
  If[! m5Ready, Missing["NotAvailable"],
  Module[{rows = m5FeatRows[m5S36], bad, lt},
    bad = Join[m5S36, <|"Features" -> Dataset[MapIndexed[
         ReplacePart[#1,
           "cum_season" -> #1["cum_season"] + m5Raw36[[First[#2], 2]]] &,
         rows]]|>];
    lt = Atl`M5`RunLT[bad]["LT-06"];
    lt["Pass"]]],
  False,
  TestID -> "M5-14 LT-06 cum season plus ace mutation"];

VerificationTest[
  If[! m5Ready, Missing["NotAvailable"],
  Module[{bad = Join[m5S36, <|"Split" -> <|
        "Boundary" -> m5S36["Split"]["Boundary"],
        "Train" -> m5S36["Split"]["Test"],
        "Test" -> m5S36["Split"]["Train"]|>|>]},
    Atl`M5`RunLT[bad]["LT-07"]["Pass"]]],
  False,
  TestID -> "M5-15 LT-07 swapped split mutation"];

(* Группа F: экспорт протокола - путь во временной папке, файл удаляется в
   конце каждого теста; удаление защищено FileExistsQ, чтобы в RED-прогоне
   (Export не выполнен, файла нет) не было посторонних сообщений. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 4],
  Module[{path = FileNameJoin[{$TemporaryDirectory, "m5-lt-test.json"}],
      res, imp, out},
    If[FileExistsQ[path], DeleteFile[path]];
    res = Atl`M5`ExportLT[m5LT36, path];
    out = If[FileExistsQ[path],
      imp = Import[path, "RawJSON"];
      {res === path, True, Sort[Keys[imp]],
       AllTrue[Values[imp], #["Pass"] &]},
      {False, False, {}, False}];
    If[FileExistsQ[path], DeleteFile[path]];
    out]],
  {True, True,
   {"LT-01", "LT-02", "LT-03", "LT-04", "LT-05", "LT-06", "LT-07", "LT-08"},
   True},
  TestID -> "M5-16 export roundtrip S36"];

VerificationTest[
  If[! m5Ready, Missing["NotAvailable"],
  Module[{path = FileNameJoin[{$TemporaryDirectory, "m5-lt-test.json"}],
      rows = m5FeatRows[m5S36], bad, out},
    If[FileExistsQ[path], DeleteFile[path]];
    bad = Join[m5S36, <|"Features" -> Dataset[MapIndexed[
         Join[#1, <|"hd" -> m5Raw36[[First[#2], 3]]|>] &, rows]]|>];
    Atl`M5`ExportLT[Atl`M5`RunLT[bad], path];
    out = If[FileExistsQ[path],
      Import[path, "RawJSON"]["LT-08"]["Pass"], $Failed];
    If[FileExistsQ[path], DeleteFile[path]];
    out]],
  False,
  TestID -> "M5-17 export keeps failing LT-08"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{path = FileNameJoin[{$TemporaryDirectory, "m5-lt-test.json"}],
      txt, out},
    If[FileExistsQ[path], DeleteFile[path]];
    Atl`M5`ExportLT[m5LTReal, path];
    out = If[FileExistsQ[path],
      txt = ReadString[path];
      {! StringContainsQ[txt, "SourcePath"],
       ! StringContainsQ[txt, "Yandex.Disk"]},
      {False, False}];
    If[FileExistsQ[path], DeleteFile[path]];
    out]],
  {True, True},
  TestID -> "M5-18 export hides machine paths"];

VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  Module[{snapshot = m5S36, lt},
    lt = Atl`M5`RunLT[m5S36];
    {AssociationQ[lt], lt["LT-07"]["Pass"], m5S36 === snapshot}]],
  ConstantArray[True, 3],
  TestID -> "M5-22 RunLT does not mutate state"];

(* Группа H: русские тексты ::usage; слова заданы
   кодовыми точками, потому что сам тест-файл ядро читает в кодировке по
   умолчанию. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  {StringContainsQ[Atl`M5`RunLT::usage,
    FromCharacterCode[{1087, 1088, 1086, 1090, 1086, 1082, 1086, 1083}]],
   StringContainsQ[Atl`M5`RunLT::usage,
    FromCharacterCode[{1091, 1090, 1077, 1095, 1082, 1080}]],
   StringContainsQ[Atl`M5`ExportLT::usage,
    FromCharacterCode[{1079, 1072, 1087, 1080, 1089, 1099, 1074, 1072, 1077,
      1090}]]}],
  ConstantArray[True, 3],
  TestID -> "M5-23 texts are Russian"];

(* Группа I: перезагрузка пакета - повторный Get не ломает символы и не
   плодит дубликат контекста в $ContextPath (идиома теста M4-19). *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  (Get[FileNameJoin[{Directory[], "wl", "M5Leakage.wl"}],
     CharacterEncoding -> "UTF-8"];
   {Atl`M5`RunLT[m5S36]["LT-07"]["Pass"],
    Count[$ContextPath, "Atl`M5`"] <= 1})],
  {True, True},
  TestID -> "M5-24 M5 reload"];

(* Переупорядочивание ключей параметров нормализации (<|"Max","Min"|> вместо
   <|"Min","Max"|>, KeySort) при тех же значениях не должно менять вердикт
   LT-04. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{feats = m5S36["NormParams"]["Features"], bad, lt},
    bad = Join[m5S36, <|"NormParams" ->
       ReplacePart[m5S36["NormParams"], "Features" -> Map[KeySort, feats]]|>];
    lt = Atl`M5`RunLT[bad]["LT-04"];
    {lt["Pass"], lt["Evidence"]["ParamMismatches"]}]],
  {True, 0},
  TestID -> "M5-25 LT-04 tolerant to parameter key order"];

(* Группа J: строгая форма - пустой state без вакуумного Pass, дробные
   индексы Split, цели по факту, RowsMatchRaw, Effective.
   state - маленькие, без реальных данных. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 5],
  Module[{bad = Join[m5S36, <|"Raw" -> {},
      "Features" -> Dataset[{}],
      "Split" -> <|"Boundary" -> 2021, "Train" -> {}, "Test" -> {}|>,
      "TrainNorm" -> Dataset[{}], "TestNorm" -> Dataset[{}]|>], lt},
    lt = Atl`M5`RunLT[bad];
    {lt["LT-01"]["Pass"], lt["LT-02"]["Pass"], lt["LT-03"]["Pass"],
     lt["LT-06"]["Pass"], lt["LT-08"]["Pass"]}]],
  ConstantArray[False, 5],
  TestID -> "M5-29 no vacuous pass on empty state"];

(* Дробный индекс в Train: Last[train] = 2.5 не проходит IntegerQ и не
   попадает в RowsTested (LT-07 при этом False по проверке индексов). *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{bad = Join[m5S36, <|"Split" ->
       ReplacePart[m5S36["Split"], "Train" -> {1, 2.5}]|>], lt},
    lt = Atl`M5`RunLT[bad];
    {lt["LT-07"]["Pass"], lt["LT-03"]["Evidence"]["RowsTested"]}]],
  {False, {1, 2, 9, 13, 18, 21, 25, 27, 33, 36}},
  TestID -> "M5-30 fractional split index handled"];

(* Цели по факту: ключ "act" удален из всех строк Features - Targets
   обязаны показать только фактически присутствующие {"ace"}. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 1],
  Module[{rows = m5FeatRows[m5S36], bad},
    bad = Join[m5S36, <|"Features" -> Dataset[Map[KeyDrop[#, {"act"}] &,
         rows]]|>];
    Atl`M5`RunLT[bad]["LT-08"]["Evidence"]["Targets"]]],
  {"ace"},
  TestID -> "M5-32 Targets reflect actual target keys"];

(* Число строк Features не совпадает с Length[Raw]: rowsMatch = False,
   строковые сравнения не выполняются, Pass LT-08 -> False. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 2],
  Module[{rows = m5FeatRows[m5S36], lt},
    lt = Atl`M5`RunLT[
      Join[m5S36, <|"Features" -> Dataset[Most[rows]]|>]]["LT-08"];
    {lt["Pass"], lt["Evidence"]["RowsMatchRaw"]}]],
  {False, False},
  TestID -> "M5-33 feature rows must match Raw"];

(* Ключ Effective в Evidence LT-03: контроль действенности возмущения
   (цель ace в f2 отличается от канонической f) виден наружу. *)
VerificationTest[
  If[! m5Ready, ConstantArray[Missing["NotAvailable"], 3],
  {KeyExistsQ[m5LT36["LT-03"]["Evidence"], "Effective"],
   m5LT36["LT-03"]["Evidence"]["Effective"],
   m5LT36["LT-03"]["Evidence"]["RowsTested"]}],
  {True, True, {1, 2, 9, 13, 18, 21, 24, 25, 27, 33, 36}},
  TestID -> "M5-34 evidence reports effectiveness"];
