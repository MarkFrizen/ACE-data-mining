(* M9Tests.wlt :: тесты модуля Atl`M9` (ассоциативные правила на
   транзакционном представлении, см. ::usage в wl/M9Association.wl и
   дизайн .agentdocs/c3-methods-design.md, разделы 1 и 4.1).
   Запуск из корня проекта:
   python aitool/wlt_probe.py wl/tests/M9Tests.wlt --timeout 180
   RED-безопасность - по правилу 12a AGENTS.md и образцу
   wl/tests/M6ClusterTests.wlt: флаг готовности по DownValues, фикстуры
   реальных данных считаются один раз под флагом (в RED - Missing["RED"]),
   первый аргумент каждого VerificationTest мал в любом состоянии,
   сравнения через TrueQ и ===. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M9Association.wl"}], CharacterEncoding -> "UTF-8"];

(* Флаг готовности - по DownValues, потому что TestReport при чтении
   файла заранее создает символы из его текста как пустыми, и проверка
   по Names дала бы ложный True *)
m9Loaded = DownValues[Atl`M9`Transactions] =!= {};

(* Фикстуры на реальных данных: состояние после M4 (нужны ключи Features
   и Split; Train - год <= 1970 по умолчанию Atl`M4`Split); считаются
   один раз под флагом, в RED вместо них Missing["RED"] *)
m9DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m9State = If[m9Loaded,
   Atl`M4`Features[Atl`M4`Split[Atl`M3`Preprocess[Atl`M2`Load[m9DataFile]]]],
   Missing["RED"]];
m9Real = If[m9Loaded, Atl`M9`AssociationStudy[m9State], Missing["RED"]];

(* M9-01, фикстура дизайн-дока 4.1: 8 транзакций вручную. Ручной счет
   правила {m07} -> act при n = 8: поддержка act 4/8 = 1/2, поддержка
   {m07} 6/8 = 3/4, поддержка правила 4/8 = 1/2,
   Confidence = (1/2)/(3/4) = 2/3, Lift = (2/3)/(1/2) = 4/3 *)
m9T01 = {{"m01", "m07", "act"}, {"m02", "m07", "act"}, {"m03", "m07", "act"},
   {"m04", "m07", "act"}, {"m05", "m07"}, {"m06", "m08"}, {"m07", "m08"},
   {"m09"}};

(* M9-01: правило {m07} -> act присутствует с точными рациональными
   метриками; у всех правил Consequent === {"act"} и Lift > 1; список
   отсортирован по убыванию Lift. В RED MineRules не вычисляется,
   ветка If возвращает False *)
VerificationTest[
  Module[{rules, target},
    rules = Atl`M9`MineRules[m9T01, 0.05, 0.6];
    If[! ListQ[rules], False,
     target = Select[rules, #["Antecedent"] === {"m07"} &];
     TrueQ[Length[target] === 1 &&
       target[[1]]["Consequent"] === {"act"} &&
       target[[1]]["Support"] === 1/2 &&
       target[[1]]["Confidence"] === 2/3 &&
       target[[1]]["Lift"] === 4/3 &&
       And @@ (#["Consequent"] === {"act"} && #["Lift"] > 1 & /@ rules) &&
       OrderedQ[-rules[[All, "Lift"]]]]]],
  True,
  TestID -> "M9-01 Exact metrics of m07 rule on synthetic transactions"];

(* M9-02, фикстура: Dataset Features из 6 строк (Date, act и пять
   бинаризуемых признаков), Split -> Train {1,2,3,4}, Test {5,6}.
   Два состояния отличаются ТОЛЬКО test-значениями признаков
   (100/200 против 0.001/0.002); train-значения одинаковы и точны,
   поэтому все пороги - точные числа и сравнение Thresholds ===
   корректно. Порог ace_lag1_high = Median[{1,3,5,7}] = 4 *)
m9T02Row[m_, v_] := <|"Date" -> {1901, m, 1}, "ace_lag1" -> v[[1]],
    "ace_lag12" -> v[[2]], "hd_lag1" -> v[[3]], "roll_mean_3" -> v[[4]],
    "cum_season" -> v[[5]], "act" -> v[[6]]|>;
m9T02Train = {
   m9T02Row[1, {1, 2, 1, 3, 10, 1}], m9T02Row[2, {3, 4, 2, 5, 20, 0}],
   m9T02Row[3, {5, 6, 3, 7, 30, 1}], m9T02Row[4, {7, 8, 4, 9, 40, 1}]};
m9SynA = <|"Features" -> Dataset[Join[m9T02Train, {
      m9T02Row[5, {100, 100, 100, 100, 100, 0}],
      m9T02Row[6, {200, 200, 200, 200, 200, 1}]}]],
    "Split" -> <|"Train" -> {1, 2, 3, 4}, "Test" -> {5, 6}|>|>;
m9SynB = <|"Features" -> Dataset[Join[m9T02Train, {
      m9T02Row[5, {0.001, 0.001, 0.001, 0.001, 0.001, 0}],
      m9T02Row[6, {0.002, 0.002, 0.002, 0.002, 0.002, 1}]}]],
    "Split" -> <|"Train" -> {1, 2, 3, 4}, "Test" -> {5, 6}|>|>;

(* M9-02: пороги двух состояний совпадают === при любых test-значениях
   (вычисляются только по train-строкам); порог ace_lag1_high === 4 *)
VerificationTest[
  If[! m9Loaded, False,
   Module[{thrA, thrB},
     thrA = Atl`M9`Transactions[m9SynA]["Thresholds"];
     thrB = Atl`M9`Transactions[m9SynB]["Thresholds"];
     TrueQ[AssociationQ[thrA] && Length[Keys[thrA]] === 5 &&
       thrA === thrB && thrA["ace_lag1_high"] === 4]]],
  True,
  TestID -> "M9-02 Thresholds use train rows only"];

(* M9-03: два вызова AssociationStudy на синтетическом состоянии дают
   === одинаковый результат; гвард AssociationQ не дает RED-прогону
   пройти молча - два невычисленных символьных выражения === равны *)
VerificationTest[
  If[! m9Loaded, False,
   Module[{r1, r2},
     r1 = Atl`M9`AssociationStudy[m9SynA];
     r2 = Atl`M9`AssociationStudy[m9SynA];
     TrueQ[AssociationQ[r1] && r1 === r2]]],
  True,
  TestID -> "M9-03 AssociationStudy deterministic"];

(* M9-04a: minSupport вне интервала (0, 1] дает $Failed и сообщение
   ::range; малая синтетика, форма - по образцу M6ClassifyTests.wlt *)
VerificationTest[Atl`M9`MineRules[{{"m01"}}, 0, 0.6], $Failed,
  {Atl`M9`MineRules::range},
  TestID -> "M9-04a Range guard rejects minSupport zero"];

(* M9-04b: minConfidence > 1 дает $Failed и сообщение ::range *)
VerificationTest[Atl`M9`MineRules[{{"m01"}}, 0.05, 1.2], $Failed,
  {Atl`M9`MineRules::range},
  TestID -> "M9-04b Range guard rejects minConfidence above one"];

(* M9-05, реальные данные под флагом готовности: 2064 транзакции,
   18 элементов универсума; все Support и Confidence правил в [0, 1],
   все Lift > 0; все 5 порогов - положительные числа (не Infinity,
   NumberQ его отсекает); в каждой транзакции ровно один календарный
   элемент m01..m12 *)
VerificationTest[
  If[! m9Loaded, False,
   Module[{rules, thr, cal},
     rules = m9Real["Rules"];
     thr = m9Real["Thresholds"];
     cal = {"m01", "m02", "m03", "m04", "m05", "m06", "m07", "m08",
       "m09", "m10", "m11", "m12"};
     TrueQ[m9Real["Counts"]["TransactionCount"] === 2064 &&
       m9Real["Counts"]["ItemCount"] === 18 &&
       Length[Keys[thr]] === 5 &&
       And @@ (NumberQ[#] && # > 0 & /@ Values[thr]) &&
       And @@ (0 <= #["Support"] <= 1 && 0 <= #["Confidence"] <= 1 &&
          #["Lift"] > 0 & /@ rules) &&
       And @@ (Length[Intersection[#, cal]] === 1 & /@
          m9Real["Transactions"])]]],
  True,
  TestID -> "M9-05 Real data counts, metric ranges, thresholds, calendar"];

(* M9-06, контракт ::usage MineRules: фильтр Support >= minSupport, где
   Support - поддержка ПРАВИЛА (антецедент вместе с act). Фикстура из
   10 транзакций: t1..t4 = {a, c, act}, t5, t6 = {a, c}, t7..t10 = {b};
   n = 10, support(act) = 4/10, support(a) = support(c) = support({a,c})
   = 6/10, support правила = 4/10 = 2/5. При minSupport = 1/2,
   minConfidence = 0.6: Confidence = (2/5)/(3/5) = 2/3 >= 0.6,
   Lift = (2/3)/(2/5) = 5/3 > 1, но Support правила 2/5 < 1/2 - по
   контракту правил быть не должно, ожидаемый результат {}. Черновик
   фильтр поддержки правила не проверяет - до фикса тест обязан
   быть RED *)
m9T06 = Join[
   ConstantArray[{"a", "c", "act"}, 4],
   ConstantArray[{"a", "c"}, 2],
   ConstantArray[{"b"}, 4]];

VerificationTest[
  If[! m9Loaded, False,
   TrueQ[Atl`M9`MineRules[m9T06, 1/2, 0.6] === {}]],
  True,
  TestID -> "M9-06 Rule support filter per contract"];
