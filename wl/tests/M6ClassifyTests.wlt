(* M6ClassifyTests.wlt :: тесты модуля Atl`M6` (классификация активности:
   K1 - бинарное решающее дерево по столбцу act; K2 - многоуровневое дерево
   по квантильным порогам ace с гардом по train: не менее 30 train-строк на класс; test-счетчики справочные;
   MajorityBaseline - мажоритарный базлайн по train; ActivityClass - уровни
   ace). Правило компактного Actual ниже обязательно для любых правок файла.
   Запуск через TestReport из корня проекта (свежее ядро, cwd = корень проекта).
   Глобальные переменные имеют префикс m6c*, потому что TestReport исполняет все
   .wlt в одном ядре; каждый тест несет TestID, чтобы сбои были адресуемыми при
   прогоне каталога.
   Факт WL 15.0.1: cm["Precision"], cm["Recall"], cm["F1Score"] объекта
   ClassifierMeasurements возвращают поклассовые ассоциации, а cm["ConfusionMatrix"]
   несет один лишний нулевой столбец (число классов + 1). *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];

(* Фикстуры: состояние на реальных данных и три модели считаются один раз на
   файл; S2F / S3L / S3F / S3T / S6 / S23 / S24 / S25 - синтетические
   состояния с проверяемыми вручную значениями; S23 / S24 / S25 и S3T
   объявлены рядом со своими тестами. *)
m6cDataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m6cState = Atl`M4`Features[Atl`M4`Split[Atl`M3`Preprocess[Atl`M2`Load[m6cDataFile]]]];
m6cFeat = Atl`M4`FeatureColumns[];
m6cRows = Normal[m6cState["Features"]];
m6cTr = m6cRows[[m6cState["Split"]["Train"]]];
m6cTe = m6cRows[[m6cState["Split"]["Test"]]];
m6cK1 = Atl`M6`ClassifyK1[m6cState];
m6cK2 = Atl`M6`ClassifyK2[m6cState];
m6cBase = Atl`M6`MajorityBaseline[m6cState];

(* Чтение столбцов признаков: строго Lookup, потому что row[feat] считает
   список имен одним ключом и дает Missing["KeyAbsent", ...] *)
m6cFeats[rows_] := Lookup[#, m6cFeat] & /@ rows;

(* Кирилличность текста: непустая строка обязана содержать хотя бы один
   код символа кириллицы (1024..1279); пустой текст дает False *)
m6cCyrillicQ[s_String] := StringLength[s] > 0 && AnyTrue[ToCharacterCode[s], (1024 <= # && # <= 1279) &];

(* RED-защита: пока пакет не реализован, модели не построены; тогда измерения не
   строятся, а тесты на реальных данных сразу возвращают списки False. Без этого
   невычисленные вызовы несут в себе весь state (млн байт), M6C-15 размножает его
   на 624 тестовые строки, а сообщения об ошибках печатают эти выражения в отчёт —
   форматирование отчёта становится бесконечным *)
m6cReady = Head[m6cK1] === ClassifierFunction && AssociationQ[m6cK2] &&
  Head[m6cK2["Model"]] === ClassifierFunction && AssociationQ[m6cBase];
m6cCm1 = If[m6cReady,
  ClassifierMeasurements[m6cK1, Thread[Rule[m6cFeats[m6cTe], m6cTe[[All, "act"]]]]],
  Missing["NotAvailable"]];

(* S2F: контроль K1 - два класса, разделимые с запасом по координате x1
   (класс 0: 0.005..0.3, класс 1: 0.705..1.0); x2 несет одну и ту же
   закономерность Mod[i, 7]/7 в обоих классах, чтобы дерево не делило по нему.
   Факт WL 15.0.1: числовой порог дерева упирается не в середину зазора
   между классами, а в край обучающей выборки левого класса (максимум x1
   класса 0 плюс-минус малый сдвиг), поэтому тестовые диапазоны вложены в
   обучающие: train = четные строки блока 1 и нечетные строки блока 2,
   test = остальные строки; class-0 test x1 max 0.295 < train max 0.3,
   class-1 test x1 min 0.71 > train min 0.705 - тестовые точки из зазора
   порог отнес бы к чужому классу *)
m6cS2FRows = Join[
   Table[<|"x1" -> N[0.3 i/60], "x2" -> N[Mod[i, 7]/7], "act" -> 0|>, {i, 60}],
   Table[<|"x1" -> N[0.7 + 0.3 i/60], "x2" -> N[Mod[i, 7]/7], "act" -> 1|>, {i, 60}]];
m6cS2F = <|"Features" -> Dataset[m6cS2FRows],
   "Split" -> <|"Boundary" -> 1,
     "Train" -> Join[Range[2, 60, 2], Range[61, 119, 2]],
     "Test" -> Join[Range[1, 60, 2], Range[62, 120, 2]]|>|>;

(* Блок строк для K2: 40 неактивных (ace = 0), 40 низких (ace = 0.125 i,
   i = 1..40, максимум ровно 5.), 40 высоких (ace = 5 + 0.125 i) *)
m6cS3Block = Join[
   Table[<|"x1" -> 0., "x2" -> 0, "ace" -> 0.|>, {40}],
   Table[With[{a = N[0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 40}],
   Table[With[{a = N[5 + 0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 40}]];

(* S3L: контроль fallback гарда - при L = 3 (пороги 3.375 и 6.75) классы
   train содержат 26/27/27 строк < 30 (строка, равная порогу, уходит
   вверх; гард считается по train), поэтому берется L = 2;
   порог - 40-я порядковая статистика 80 ненулевых train ace: умолчательный
   Quantile не интерполирует и дает ровно 5. *)
m6cS3LRows = Join[m6cS3Block, m6cS3Block];
m6cS3L = <|"Features" -> Dataset[m6cS3LRows],
   "Split" -> <|"Train" -> Range[120], "Test" -> Range[121, 240]|>|>;

(* S3F: отказ гарда - короткий блок становится train-частью (50 ненулевых
   ace): при L = 3 (пороги 2.125 и 4.25) классы train содержат 16/17/17
   строк (строка, равная порогу, уходит вверх), при L = 2 медиана
   равна 3.125 и классы train дают 24/26 (строка ace = 3.125 по
   инклюзивному правилу уходит вверх); гард по train не проходит ни при
   каком L, ::guard сообщает минимальную численность 24 *)
m6cS3FRows = Join[
   Join[Table[<|"x1" -> 0., "x2" -> 0, "ace" -> 0.|>, {40}],
    Table[With[{a = N[0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 40}],
    Table[With[{a = N[5 + 0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 10}]],
   m6cS3Block];
m6cS3F = <|"Features" -> Dataset[m6cS3FRows],
   "Split" -> <|"Train" -> Range[90], "Test" -> Range[91, 210]|>|>;

(* S6: базлайн - мажоритарный класс берется из train (класс 1: 3 из 5);
   в train+test доминирует класс 0 (5 из 8), но ответ - класс 1, взятый
   только из train: мутант мажоритарного класса по всем строкам дает 0
   и убивается этим тестом *)
m6cS6Acts = {1, 1, 1, 0, 0, 0, 0, 0};
m6cS6Rows = Table[<|"x1" -> N[i], "act" -> m6cS6Acts[[i]]|>, {i, 8}];
m6cS6 = <|"Features" -> Dataset[m6cS6Rows],
   "Split" -> <|"Train" -> Range[5], "Test" -> Range[6, 8]|>|>;

(* Правило файла: Actual любого теста обязан быть компактным в любом
   состоянии, включая RED (пакета еще нет) и любую регрессию: TestReport
   форматирует Actual всех упавших тестов, и большое невычисленное
   выражение со встроенным состоянием делает форматирование отчета
   невыносимо медленным. Поэтому каждое сравнение в Actual обернуто в
   TrueQ, а Expected - это ровно ConstantArray[True, n]. Кроме того, ни
   Actual, ни сообщения, возникшие при вычислении теста, не должны нести в
   себе полное состояние: тесты на реальных данных защищены проверкой
   m6cReady и в RED сразу дают False. *)
(* M6C-01: контроль K1 на синтетике - классы разделимы с запасом, дерево
   обязано давать точность ровно 1 на train и test и верные предсказания
   для четырех контрольных точек по обе стороны границы x1 = 0.5 *)
VerificationTest[
  Module[{k = Atl`M6`ClassifyK1[m6cS2F], tr, te, cmtr, cmte},
   tr = m6cS2FRows[[m6cS2F["Split"]["Train"]]];
   te = m6cS2FRows[[m6cS2F["Split"]["Test"]]];
   cmtr = ClassifierMeasurements[k,
     Thread[Rule[Lookup[#, {"x1", "x2"}] & /@ tr, tr[[All, "act"]]]]];
   cmte = ClassifierMeasurements[k,
     Thread[Rule[Lookup[#, {"x1", "x2"}] & /@ te, te[[All, "act"]]]]];
   {TrueQ[Information[k, "ExampleNumber"] == 60],
    TrueQ[Information[k, "Classes"] == {0, 1}],
    TrueQ[Information[k, "FeatureNames"] == {"x1", "x2"}],
    TrueQ[cmtr["Accuracy"] == 1],
    TrueQ[k[{{0.1, 0.5}, {0.9, 0.5}, {0.2, 0.9}, {0.8, 0.1}}] == {0, 1, 0, 1}],
    TrueQ[cmte["Accuracy"] == 1]}],
  ConstantArray[True, 6],
  TestID -> "M6C-01 classk1 separable control accuracy 1"];

(* M6C-02: метод, классы и имена признаков у K1 на реальных данных;
   имена признаков обязаны совпадать с Atl`M4`FeatureColumns[] *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 4],
   {Head[m6cK1], Information[m6cK1, "Method"], Information[m6cK1, "Classes"],
    Information[m6cK1, "FeatureNames"]}],
  {ClassifierFunction, "DecisionTree", {0, 1}, m6cFeat},
  TestID -> "M6C-02 classk1 method and classes"];

(* M6C-03: K1 обучается только на полных train-строках (1428 из 1440; 12
   строк 1851 с Missing в lag-12 исключены), тестовые строки не фильтруются *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 4],
   {TrueQ[Information[m6cK1, "ExampleNumber"] == 1428],
    TrueQ[Length[Select[m6cTr, AllTrue[Lookup[#, m6cFeat], Not@*MissingQ] &]] == 1428],
    TrueQ[Pick[Range[Length[m6cTr]],
       AllTrue[Lookup[#, m6cFeat], Not@*MissingQ] & /@ m6cTr, False] == Range[12]],
    TrueQ[AllTrue[m6cTe, AllTrue[Lookup[#, m6cFeat], Not@*MissingQ] &]]}],
  ConstantArray[True, 4],
  TestID -> "M6C-03 classk1 trains on complete rows only"];

(* M6C-04: точность K1 на тесте обязана превосходить мажоритарный базлайн *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 3],
   Module[{cm = m6cCm1},
    {TrueQ[Abs[cm["Accuracy"] - 474/624] < 10^-12],
     TrueQ[Abs[cm["AccuracyBaseline"] - 352/624] < 10^-12],
     TrueQ[cm["Accuracy"] > cm["AccuracyBaseline"]]}]],
  ConstantArray[True, 3],
  TestID -> "M6C-04 classk1 test accuracy beats baseline"];

(* M6C-05: метрики положительного класса K1; F1 сверяется и с вычисленным
   в тесте 2 P R / (P + R) из тех же долей, и с измеренным значением *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 4],
   Module[{cm = m6cCm1, p = 154/186, r = 154/272},
    {TrueQ[Abs[cm["Precision"][1] - p] < 10^-12],
     TrueQ[Abs[cm["Recall"][1] - r] < 10^-12],
     TrueQ[Abs[cm["F1Score"][1] - 2 p r/(p + r)] < 10^-12],
     TrueQ[Abs[cm["F1Score"][1] - 0.6724890829694323] < 10^-12]}]],
  ConstantArray[True, 4],
  TestID -> "M6C-05 classk1 positive-class metrics"];

(* M6C-06: матрица ошибок K1; лишний нулевой столбец (классы + 1) - факт
   WL 15.0.1, сумма всех элементов равна размеру теста *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 3],
   Module[{m = m6cCm1["ConfusionMatrix"]},
    {TrueQ[Dimensions[m] == {2, 3}],
     TrueQ[m == {{320, 32, 0}, {118, 154, 0}}],
     TrueQ[Total[m, 2] == 624]}]],
  ConstantArray[True, 3],
  TestID -> "M6C-06 classk1 confusion matrix"];

(* M6C-07: воспроизводимость K1 - дерево с опциями по умолчанию
   детерминировано, повторное обучение дает те же предсказания на тесте *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 3],
   Module[{pr1 = m6cK1[m6cFeats[m6cTe]], pr2},
    pr2 = Atl`M6`ClassifyK1[m6cState][m6cFeats[m6cTe]];
    {TrueQ[Length[pr1] == 624],
     TrueQ[AllTrue[pr1, MemberQ[{0, 1}, #] &]],
     TrueQ[pr2 === pr1]}]],
  ConstantArray[True, 3],
  TestID -> "M6C-07 classk1 reproducible"];

(* M6C-08: K1 читает только ключи Features и Split; ключи нормализации из
   M4 игнорируются. Сравнение через === вычисляется всегда, поэтому Actual
   компактный в RED: невычисленный ClassifyK1 со встроенным
   Join[m6cState, ...] (весь набор данных) раздуло бы отчет при
   форматировании *)
VerificationTest[
  If[! m6cReady, False,
   Atl`M6`ClassifyK1[
     Join[m6cState, <|"TrainNorm" -> "bogus", "TestNorm" -> "bogus"|>]][
     m6cFeats[m6cTe]] === m6cK1[m6cFeats[m6cTe]]],
  True,
  TestID -> "M6C-08 classk1 ignores normalization keys"];

(* M6C-10: базлайн на реальных данных - мажоритарный класс 0, доли точные;
   AccuracyBaseline измерений K1 обязан совпасть с долей класса в тесте *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 7],
   {TrueQ[Keys[m6cBase] == {"Class", "AccuracyTrain", "AccuracyTest", "AccuracyFull"}],
    TrueQ[m6cBase["Class"] == 0],
    TrueQ[m6cBase["AccuracyFull"] === 1272/2064],
    TrueQ[Abs[N[m6cBase["AccuracyFull"], 8] - 0.6163] < 10^-4],
    TrueQ[m6cBase["AccuracyTrain"] === 920/1440],
    TrueQ[m6cBase["AccuracyTest"] === 352/624],
    TrueQ[m6cCm1["AccuracyBaseline"] == N[m6cBase["AccuracyTest"]]]}],
  ConstantArray[True, 7],
  TestID -> "M6C-10 majoritybaseline real data"];

(* M6C-11: базлайн берет мажоритарный класс из train, а не из всех строк:
   в train+test доминирует класс 0 (5 из 8), но ответ - класс 1 (3 из 5
   train), его доля в test равна нулю *)
VerificationTest[
  Module[{b = Atl`M6`MajorityBaseline[m6cS6]},
   {TrueQ[b["Class"] === 1],
    TrueQ[b["AccuracyTrain"] === 3/5],
    TrueQ[b["AccuracyTest"] === 0],
    TrueQ[b["AccuracyFull"] === 3/8]}],
  ConstantArray[True, 4],
  TestID -> "M6C-11 majoritybaseline majority from train"];

(* M6C-13: ActivityClass: ace <= 0 -> класс 0, иначе 1 + число порогов t с
   t <= ace; граница включительна (5.7 -> 2 при {5.7, 22.}), поэтому и
   ace = 5. при {5.} дает класс 2, а не 1 *)
VerificationTest[
  {Atl`M6`ActivityClass[0, {5.7, 22.}], Atl`M6`ActivityClass[0.1, {5.7, 22.}],
   Atl`M6`ActivityClass[5.7, {5.7, 22.}], Atl`M6`ActivityClass[5.8, {5.7, 22.}],
   Atl`M6`ActivityClass[22., {5.7, 22.}], Atl`M6`ActivityClass[100, {5.7, 22.}],
   Atl`M6`ActivityClass[0, {5.}], Atl`M6`ActivityClass[5., {5.}],
   Atl`M6`ActivityClass[5.1, {5.}]},
  {0, 1, 2, 2, 3, 3, 0, 2, 2},
  TestID -> "M6C-13 activityclass levels"];

(* M6C-14: K2 на реальных данных при L = 3: ключи результата, классы 0..3,
   пороги-квантили {5.7, 22.} и счетчики классов по train и test *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 9],
   {AssociationQ[m6cK2],
    TrueQ[Sort[Keys[m6cK2]] == {"ClassCounts", "L", "Model", "Thresholds"}],
    TrueQ[m6cK2["L"] == 3],
    TrueQ[Information[m6cK2["Model"], "Classes"] == {0, 1, 2, 3}],
    TrueQ[Information[m6cK2["Model"], "ExampleNumber"] == 1428],
    TrueQ[Information[m6cK2["Model"], "Method"] == "DecisionTree"],
    TrueQ[m6cK2["Thresholds"] == {5.7, 22.}],
    TrueQ[KeySort[m6cK2["ClassCounts"]["Train"]] ==
      KeySort[<|0 -> 920, 1 -> 172, 2 -> 174, 3 -> 174|>]],
    TrueQ[KeySort[m6cK2["ClassCounts"]["Test"]] ==
      KeySort[<|0 -> 352, 1 -> 110, 2 -> 81, 3 -> 81|>]]}],
  ConstantArray[True, 9],
  TestID -> "M6C-14 classk2 real data L3"];

(* M6C-15: макро-метрики K2 на тесте; макро - невзвешенное среднее
   поклассовых значений. Оракул независим от кода метрик WL: {p, r, f1}
   каждого класса считаются из матрицы ошибок (без лишнего нулевого
   столбца): p = CM[[k, k]] / сумма столбца, r = CM[[k, k]] / сумма строки,
   f1 = 2 p r / (p + r) *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 12],
   Module[{cm = ClassifierMeasurements[m6cK2["Model"],
       Thread[Rule[m6cFeats[m6cTe],
         Atl`M6`ActivityClass[#, m6cK2["Thresholds"]] & /@ m6cTe[[All, "ace"]]]]],
     mx, or},
    mx = Most /@ cm["ConfusionMatrix"];
    or = Table[Module[{tp = mx[[k, k]], col = Total[mx[[All, k]]],
        row = Total[mx[[k]]], p, r},
       If[tp == 0, {0., 0., 0.}, p = tp/col; r = tp/row; {p, r, 2 p r/(p + r)}]], {k, 4}];
    {TrueQ[Abs[cm["Accuracy"] - 415/624] < 10^-12],
     TrueQ[Keys[cm["Precision"]] == {0, 1, 2, 3}],
     TrueQ[And @@ Table[Abs[or[[k, 1]] - cm["Precision"][k - 1]] < 10^-12, {k, 4}]],
     TrueQ[And @@ Table[Abs[or[[k, 2]] - cm["Recall"][k - 1]] < 10^-12, {k, 4}]],
     TrueQ[And @@ Table[Abs[or[[k, 3]] - cm["F1Score"][k - 1]] < 10^-12, {k, 4}]],
     TrueQ[Abs[Mean[Values[cm["Precision"]]] - Mean[or[[All, 1]]]] < 10^-12],
     TrueQ[Abs[Mean[Values[cm["Precision"]]] - 0.5294347772152059] < 10^-6],
     TrueQ[Abs[Mean[Values[cm["Recall"]]] - Mean[or[[All, 2]]]] < 10^-12],
     TrueQ[Abs[Mean[Values[cm["Recall"]]] - 0.5125105218855219] < 10^-6],
     TrueQ[Abs[Mean[Values[cm["F1Score"]]] - Mean[or[[All, 3]]]] < 10^-12],
     TrueQ[Abs[Mean[Values[cm["F1Score"]]] - 0.5149818551502099] < 10^-6],
     TrueQ[Abs[cm["AccuracyBaseline"] - 352/624] < 10^-12]}]],
  ConstantArray[True, 12],
  TestID -> "M6C-15 classk2 macro metrics"];

(* M6C-16: гард K2 на S3L - при L = 3 классы train содержат 26/27/27
   строк < 30 (гард считается по train), поэтому берется L = 2; порог
   равен 40-й порядковой статистике ненулевых train ace: умолчательный
   Quantile не интерполирует и дает ровно 5.; счетчики классов 39/41, а не
   40/40, потому что строка с ace = 5. при инклюзивном правиле t <= ace
   попадает в верхний класс *)
VerificationTest[
  Module[{r = Atl`M6`ClassifyK2[m6cS3L], nz},
   nz = Select[m6cS3LRows[[m6cS3L["Split"]["Train"]]][[All, "ace"]], # > 0 &];
   {TrueQ[r["L"] == 2],
    TrueQ[Information[r["Model"], "Classes"] == {0, 1, 2}],
    TrueQ[r["Thresholds"] == Quantile[nz, {1/2}]],
    TrueQ[r["Thresholds"] == {5.}],
    TrueQ[KeySort[r["ClassCounts"]["Train"]] ==
      KeySort[<|0 -> 40, 1 -> 39, 2 -> 41|>]],
    TrueQ[KeySort[r["ClassCounts"]["Test"]] ==
      KeySort[<|0 -> 40, 1 -> 39, 2 -> 41|>]]}],
  ConstantArray[True, 6],
  TestID -> "M6C-16 classk2 guard fallback L2"];

(* M6C-17: отказ гарда на S3F - короткий блок в роли train, гард по train
   не проходит ни при каком L; результат $Failed и одно сообщение ::guard *)
VerificationTest[Atl`M6`ClassifyK2[m6cS3F], $Failed, {Atl`M6`ClassifyK2::guard},
  TestID -> "M6C-17 classk2 guard failure"];

(* M6C-18: K2 требует целого L >= 2 (::level) *)
VerificationTest[Atl`M6`ClassifyK2[m6cS3L, 1], $Failed,
  {Atl`M6`ClassifyK2::level},
  TestID -> "M6C-18a classk2 level one rejected"];
VerificationTest[Atl`M6`ClassifyK2[m6cS3L, 2.5], $Failed,
  {Atl`M6`ClassifyK2::level},
  TestID -> "M6C-18b classk2 fractional level rejected"];

(* M6C-20: воспроизводимость K2 - повторный вызов дает те же пороги и те же
   предсказания модели на тестовых строках; guard m6cReady заодно убирает
   фиктивный проход в RED, где два одинаковых невычисленных выражения
   сравниваются как равные *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 2],
   Module[{r = Atl`M6`ClassifyK2[m6cState],
     pr1 = m6cK2["Model"][m6cFeats[m6cTe]]},
    {TrueQ[r["Thresholds"] == m6cK2["Thresholds"]],
     TrueQ[r["Model"][m6cFeats[m6cTe]] === pr1]}]],
  ConstantArray[True, 2],
  TestID -> "M6C-20 classk2 reproducible"];

(* M6C-21: перезагрузка пакета безопасна: двойной Get без сообщений
   (VerificationTest падает на любом сообщении), функция работает и K1
   заново строится на синтетическом контроле после перезагрузки *)
VerificationTest[
  (Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}],
     CharacterEncoding -> "UTF-8"];
   Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}],
     CharacterEncoding -> "UTF-8"];
   {Atl`M6`ActivityClass[5.7, {5.7, 22.}],
    Information[Atl`M6`ClassifyK1[m6cS2F], "ExampleNumber"]}),
  {2, 60},
  TestID -> "M6C-21 M6 reload"];

(* M6C-22: русские тексты usage и сообщений и загрузка пакета как UTF-8:
   кириллица в строковых литералах верна только при
   Get[..., CharacterEncoding -> "UTF-8"]; слова заданы кодовыми точками,
   потому что сам тест-файл ядро читает в кодировке по умолчанию. Факт
   WL 15.0.1: Messages[sym] возвращает элементы вида HoldPattern[sym::tag]
   :> текст и включает usage, поэтому все тексты символа берутся как
   Last /@ Messages[sym] (Apply вычисляет символ раньше HoldAll-вызова);
   каждый текст обязан содержать код символа кириллицы (1024..1279) -
   проверка m6cCyrillicQ выше *)
VerificationTest[
  Module[{names = {"ClassifyK1", "ClassifyK2", "ActivityClass", "MajorityBaseline"},
     texts},
   texts = Flatten[
     Table[Last /@ Apply[Messages, {ToExpression["Atl`M6`" <> name]}], {name, names}]];
   {TrueQ[Length[texts] === 6],
    TrueQ[AllTrue[texts, m6cCyrillicQ]],
    TrueQ[AllTrue[texts, StringQ]],
    StringContainsQ[Atl`M6`ClassifyK1::usage,
     FromCharacterCode[{1087, 1088, 1080, 1079, 1085, 1072, 1082}]],
    StringContainsQ[Atl`M6`ClassifyK2::level,
     FromCharacterCode[{1091, 1088, 1086, 1074, 1085, 1077, 1081}]],
    StringContainsQ[Atl`M6`ClassifyK2::guard,
     FromCharacterCode[{1082, 1083, 1072, 1089, 1089}]],
    StringContainsQ[Atl`M6`MajorityBaseline::usage,
     FromCharacterCode[{1084, 1072, 1078, 1086, 1088, 1080, 1090, 1072, 1088}]]}],
  ConstantArray[True, 7],
  TestID -> "M6C-22 texts are Russian and UTF-8 decoded"];

(* Фикстуры: S23 - гард по train проходит на минимальном классе ровно 30,
   S24 - не проходит на 29, S25 - столбец hd не становится признаком *)
m6cS23Block = Join[
   Table[<|"x1" -> 0., "x2" -> 0, "ace" -> 0.|>, {40}],
   Table[With[{a = N[0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 31}],
   Table[With[{a = N[5 + 0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 30}]];
m6cS23Rows = Join[m6cS23Block, m6cS23Block];
m6cS23 = <|"Features" -> Dataset[m6cS23Rows],
   "Split" -> <|"Train" -> Range[101], "Test" -> Range[102, 202]|>|>;

m6cS24Block = Join[
   Table[<|"x1" -> 0., "x2" -> 0, "ace" -> 0.|>, {40}],
   Table[With[{a = N[0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 30}],
   Table[With[{a = N[5 + 0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 29}]];
m6cS24Rows = Join[m6cS24Block, m6cS24Block];
m6cS24 = <|"Features" -> Dataset[m6cS24Rows],
   "Split" -> <|"Train" -> Range[99], "Test" -> Range[100, 198]|>|>;

m6cS25Rows = Table[<|"x1" -> N[i], "hd" -> N[10 - i], "act" -> Mod[i, 2]|>, {i, 6}];
m6cS25 = <|"Features" -> Dataset[m6cS25Rows],
   "Split" -> <|"Train" -> Range[4], "Test" -> Range[5, 6]|>|>;

(* M6C-23: гард по train проходит на границе - минимальный класс train
   ровно 30; при L = 3 низкий класс train мал, берется L = 2; порог - 31-я
   порядковая статистика 61 ненулевого train ace (умолчательный Quantile
   не интерполирует) = 3.875; строка ace = 3.875 равна порогу и по
   инклюзивному правилу t <= ace уходит в верхний класс, счетчики train
   40/30/31 *)
VerificationTest[
  Module[{r = Atl`M6`ClassifyK2[m6cS23]},
   {TrueQ[r["L"] === 2],
    TrueQ[r["Thresholds"] === {3.875}],
    TrueQ[KeySort[r["ClassCounts"]["Train"]] ==
      KeySort[<|0 -> 40, 1 -> 30, 2 -> 31|>]],
    TrueQ[Information[r["Model"], "Classes"] === {0, 1, 2}]}],
  ConstantArray[True, 4],
  TestID -> "M6C-23 classk2 guard boundary 30 passes"];

(* M6C-24: гард по train не проходит на 29: при L = 2 порог - 30-я
   порядковая статистика 59 ненулевых train ace (умолчательный Quantile не
   интерполирует) = 3.75; строка ace = 3.75 уходит в верхний класс, классы
   train 29/30; при L = 3 низкий класс train еще меньше; $Failed с ::guard *)
VerificationTest[Atl`M6`ClassifyK2[m6cS24], $Failed, {Atl`M6`ClassifyK2::guard},
  TestID -> "M6C-24 classk2 guard boundary 29 fails"];

(* M6C-25: одновременный hd не становится признаком: deny-list
   признаков содержит hd наряду с Date, ace и act *)
VerificationTest[
  Module[{k = Atl`M6`ClassifyK1[m6cS25]},
   {TrueQ[Information[k, "FeatureNames"] === {"x1"}],
    TrueQ[Information[k, "ExampleNumber"] === 4]}],
  ConstantArray[True, 2],
  TestID -> "M6C-25 classk1 hd column not a feature"];

(* M6C-30: явный L = 2 на реальных данных - гард по train проходит без
   отката, модель обучается на всех 1428 полных train-строках *)
VerificationTest[
  If[! m6cReady, ConstantArray[False, 5],
   Module[{r = Atl`M6`ClassifyK2[m6cState, 2]},
    {TrueQ[r["L"] === 2],
     TrueQ[Information[r["Model"], "Classes"] === {0, 1, 2}],
     TrueQ[Information[r["Model"], "ExampleNumber"] === 1428],
     TrueQ[Total[Values[r["ClassCounts"]["Train"]]] === 1440],
     TrueQ[Min[Values[r["ClassCounts"]["Train"]]] >= 30]}]],
  ConstantArray[True, 5],
  TestID -> "M6C-30 classk2 explicit L2 real data"];

(* S3T: слабый тест не влияет на выбор L - train = полный блок (порог 5.,
   классы train 40/39/41 при L = 2), test = короткий блок, где верхний
   класс насчитывает 11 строк; при L = 3 классы train 26/27/27 -> L = 2;
   тестовый класс из 11 строк только фиксируется в ClassCounts и не может
   вызвать $Failed (мутант с гардом train+test здесь дает $Failed) *)
m6cS3TRows = Join[m6cS3Block,
   Join[Table[<|"x1" -> 0., "x2" -> 0, "ace" -> 0.|>, {40}],
    Table[With[{a = N[0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 40}],
    Table[With[{a = N[5 + 0.125 i]}, <|"x1" -> a, "x2" -> Boole[a > 0], "ace" -> a|>], {i, 10}]]];
m6cS3T = <|"Features" -> Dataset[m6cS3TRows],
   "Split" -> <|"Train" -> Range[120], "Test" -> Range[121, 210]|>|>;

(* M6C-32: тестовые счетчики не влияют на выбор L: при L = 3 классы train
   26/27/27 -> L = 2; тестовый класс из 11 строк только отчетный *)
VerificationTest[
  Module[{r = Atl`M6`ClassifyK2[m6cS3T]},
   {TrueQ[r["L"] === 2],
    TrueQ[r["Thresholds"] === {5.}],
    TrueQ[Information[r["Model"], "Classes"] === {0, 1, 2}],
    TrueQ[KeySort[r["ClassCounts"]["Train"]] ==
      KeySort[<|0 -> 40, 1 -> 39, 2 -> 41|>]],
    TrueQ[KeySort[r["ClassCounts"]["Test"]] ==
      KeySort[<|0 -> 40, 1 -> 39, 2 -> 11|>]]}],
  ConstantArray[True, 5],
  TestID -> "M6C-32 classk2 test counts do not influence L"];

(* M6C-33: явный L = 2 не пропускает гард: S24 с классом train из 29 строк
   падает и при явно заданных двух уровнях *)
VerificationTest[Atl`M6`ClassifyK2[m6cS24, 2], $Failed,
  {Atl`M6`ClassifyK2::guard},
  TestID -> "M6C-33 classk2 explicit L2 still guarded"];
