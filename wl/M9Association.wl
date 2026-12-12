(* M9Association.wl :: Atl`M9` — поиск ассоциативных правил на транзакционном
   представлении данных (четвёртое представление, п. 2.2 ПЗ; находка F-04).
   Транзакция = месяц (2064 транзакции), элементы — календарные m01..m12,
   бинаризованные прошлые признаки ace_lag1_high, ace_lag12_high, hd_lag1_high,
   roll_mean_3_high, cum_season_high (пороги — медианы положительных
   train-значений) и целевой элемент act. Правила: антецедент — только
   календарные и прошлые элементы, консеквент — act; описательные ассоциации,
   будущее не используется, утечки нет (согласовано с культурой M5: признаки
   не позднее t-1, одновременный HD(t) предиктором не служит). Собственный
   поуровневый (Apriori-подобный) поиск частых наборов до размера 3:
   в стандартной поставке WL майнера ассоциативных правил нет, п. 2.1 ПЗ
   прямо предусматривает собственные реализации. Модуль подключается после
   M4, читает ключи Features и Split состояния, ничего в состоянии не меняет
   и не вызывает другие модули. Стохастики нет, результат детерминирован.
   Загрузка: Get[..., CharacterEncoding -> "UTF-8"] (кириллица в литералах).
   ЧЕРНОВИК: не тестировался, ожидает VPN. Wolfram-прогоны не выполнялись. *)

BeginPackage["Atl`M9`"];

Atl`M9`Transactions::usage = "Atl`M9`Transactions[state] строит транзакционное представление и возвращает ассоциацию с ключами Thresholds (имя элемента -> порог бинаризации, 5 позиций), Items (полный упорядоченный список имён элементов, 18 позиций) и Transactions (по одной транзакции на строку Features; транзакция — отсортированный список имён элементов). Транзакция = месяц: элементы — календарные m01..m12 (номер месяца из ключа Date), бинаризованные прошлые признаки ace_lag1_high, ace_lag12_high, hd_lag1_high, roll_mean_3_high, cum_season_high (элемент присутствует, если значение признака не Missing и >= порогу) и целевой act (активность месяца, ace > 0). Пороги — медианы положительных не-Missing значений соответствующих признаков ТОЛЬКО по train-строкам (Split -> Train), применяются ко всем строкам; у признака без положительных train-значений порог Infinity (элемент не возникает никогда). Missing превращается в отсутствие элемента. Будущее не читается: бинаризуются только лаговые и накопленные прошлые признаки, утечки нет. Читаются только ключи Features и Split; при их отсутствии — $Failed с сообщением Atl`M9`Transactions::nokeys; не-ассоциация остаётся невычисленной.";

Atl`M9`MineRules::usage = "Atl`M9`MineRules[transactions, minSupport: 0.05, minConfidence: 0.6] добывает ассоциативные правила собственным поуровневым (Apriori-подобным) поиском: частые одиночные элементы, затем правила с антецедентом из 1 или 2 нецелевых частых элементов и консеквентом act (наборы до размера 3). Возвращает список ассоциаций с ключами Antecedent (список имён элементов), Consequent (всегда {act}), Support (точная рациональная доля транзакций, содержащих антецедент вместе с act), Confidence (Support/Support[антецедента]) и Lift (Confidence/Support[act]). Фильтры: Support >= minSupport, Confidence >= minConfidence, Lift > 1. Сортировка — по убыванию Lift, при равенстве по убыванию Support, далее по антецеденту; стохастики нет, результат детерминирован. minSupport и minConfidence вне интервала (0, 1] (нечисловое значение считается вне интервала) дают $Failed с сообщением Atl`M9`MineRules::range. Пустой список транзакций и нулевая поддержка act (lift не определён) дают пустой список. transactions — список списков имён элементов; форма транзакций не проверяется.";

Atl`M9`AssociationStudy::usage = "Atl`M9`AssociationStudy[state, minSupport: 0.05, minConfidence: 0.6] объединяет Atl`M9`Transactions и Atl`M9`MineRules и возвращает ассоциацию с ключами Thresholds, Items, Transactions (см. Atl`M9`Transactions), Rules (см. Atl`M9`MineRules) и Counts — счётчики <|TransactionCount -> число транзакций, ItemCount -> число элементов универсума, RuleCount -> число найденных правил|>. При отказе любого шага возвращается $Failed этого шага. Описательная ветвь, параллельная моделированию Atl`M6: результат предназначен для таблицы топ-правил в M8 и раздела 4 ПЗ.";

Begin["`Private`"];

(* Сообщения по-русски (правило 11 AGENTS.md) *)
Atl`M9`Transactions::nokeys = "В состоянии нет ключа `1`; ожидаются ключи Features и Split как после Atl`M4`Features и Atl`M4`Split.";
Atl`M9`MineRules::range = "Параметр `1` равен `2`, а должен лежать в интервале (0, 1].";

(* Целевой элемент и соответствие «бинаризованный элемент -> признак Features».
   Имена элементов — английские строки (правило 11); состав согласован с
   Atl`M4`FeatureColumns[]: берутся лаговые и оконные признаки, значения
   которых относятся к прошлому (month_sin/month_cos не бинаризуются —
   календарная информация представлена элементами m01..m12) *)
$targetItem = "act";
$binItems = <|
   "ace_lag1_high" -> "ace_lag1",
   "ace_lag12_high" -> "ace_lag12",
   "hd_lag1_high" -> "hd_lag1",
   "roll_mean_3_high" -> "roll_mean_3",
   "cum_season_high" -> "cum_season"|>;

(* Полный универсум элементов представления: 12 календарных + 5
   бинаризованных + целевой = 18 *)
$itemUniverse := Sort[Join[
   Table["m" <> IntegerString[m, 10, 2], {m, 1, 12}],
   Keys[$binItems], {$targetItem}]];

(* Положительные не-Missing значения признака. Порог — медиана ТОЛЬКО по ним:
   медиана по всем значениям выродилась бы в 0 (у cum_season месяцы 1-6 —
   точные нули по построению, см. cumSeason в M4Split.wl), и условие
   «значение >= 0» выполнялось бы почти для всех строк *)
positiveVals[vals_List] := Select[vals, (! MissingQ[#]) && (# > 0) &];

thresholdOf[vals_List] := Module[{pos = positiveVals[vals]},
   If[pos === {}, Infinity, Median[pos]]];

(* Элемент бинаризованного признака: значение не Missing и >= порога *)
binItemQ[row_Association, item_String, thr_Association] :=
   With[{v = row[$binItems[item]]}, (! MissingQ[v]) && (v >= thr[item])];

(* Транзакция одного месяца (строки Features): календарный элемент по номеру
   месяца, присутствующие бинаризованные элементы и целевой act при
   активности; Sort — канонический порядок имён для детерминированного
   подсчёта поддержки *)
transactionOf[row_Association, thr_Association] := Sort @ Join[
   {"m" <> IntegerString[row["Date"][[2]], 10, 2]},
   Select[Keys[$binItems], binItemQ[row, #, thr] &],
   If[row["act"] == 1, {$targetItem}, {}]];

(* Пороги бинаризации вычисляются ТОЛЬКО по train-строкам (Split -> Train)
   и применяются ко всем строкам; Missing при вычислении порога исключается *)
Transactions[state_Association] := Module[{rows, trainIdx, thr},
   Which[
     ! KeyExistsQ[state, "Features"],
       Message[Atl`M9`Transactions::nokeys, "Features"]; Return[$Failed, Module],
     ! KeyExistsQ[state, "Split"],
       Message[Atl`M9`Transactions::nokeys, "Split"]; Return[$Failed, Module]];
   rows = Normal[state["Features"]];
   trainIdx = state["Split"]["Train"];
   thr = Association @ Table[
      it -> thresholdOf[rows[[trainIdx, $binItems[it]]]],
      {it, Keys[$binItems]}];
   <|"Thresholds" -> thr,
     "Items" -> $itemUniverse,
     (* скобки обязательны: без них & (приоритет ниже ->) оборачивает всё
        правило, Map даёт список правил "Transactions" -> …, и ассоциация
        схлопывает дубликаты в транзакцию последней строки *)
     "Transactions" -> (transactionOf[#, thr] &) /@ rows|>];

(* Транзакция содержит набор: каждый элемент набора входит в транзакцию;
   перебор по 2064 транзакциям при универсуме 18 элементов — объём мал *)
setInQ[items_List, tr_List] := And @@ Table[MemberQ[tr, i], {i, items}];

supportCount[trans_List, items_List] := Count[trans, t_List /; setInQ[items, t]];

(* Поуровневый (Apriori-подобный) поиск: частые одиночные элементы,
   затем правила с антецедентом из 1 и из 2 частых нецелевых элементов
   (анти-монотонность поддержки: антецедент состоит только из частых);
   глубина ограничена наборами размера 3 — антецедент <= 2 элементов + act *)
MineRules[transactions_List, minSupport_: 0.05, minConfidence_: 0.6] := Module[
   {n, items, actSupp, freq, rules, suppP, suppPT, conf, lift, x},
   If[! TrueQ[0 < minSupport <= 1],
     Message[Atl`M9`MineRules::range, "minSupport", minSupport];
     Return[$Failed, Module]];
   If[! TrueQ[0 < minConfidence <= 1],
     Message[Atl`M9`MineRules::range, "minConfidence", minConfidence];
     Return[$Failed, Module]];
   n = Length[transactions];
   If[n === 0, Return[{}, Module]];
   items = DeleteDuplicates[Sort[Flatten[transactions]]];
   actSupp = supportCount[transactions, {$targetItem}]/n;
   (* при нулевой поддержке act lift не определён — правил нет *)
   If[actSupp == 0, Return[{}, Module]];
   (* поуровневый шаг 1: частые нецелевые элементы *)
   freq = Select[Select[items, # =!= $targetItem &],
     supportCount[transactions, {#}]/n >= minSupport &];
   rules = {};
   (* правила с антецедентом из одного элемента *)
   Do[
     suppP = supportCount[transactions, {x}]/n;
     suppPT = supportCount[transactions, {x, $targetItem}]/n;
     conf = suppPT/suppP; lift = conf/actSupp;
     (* фильтр поддержки ПРАВИЛА (антецедент вместе с act), а не только
        антецедента - контракт ::usage MineRules (Support >= minSupport) *)
     If[suppPT >= minSupport && conf >= minConfidence && lift > 1,
       AppendTo[rules, <|"Antecedent" -> {x}, "Consequent" -> {$targetItem},
          "Support" -> suppPT, "Confidence" -> conf, "Lift" -> lift|>]],
     {x, freq}];
   (* правила с антецедентом из пары частых элементов: перебор пар i < j *)
   Do[
     If[supportCount[transactions, {freq[[i]], freq[[j]]}]/n >= minSupport,
       suppP = supportCount[transactions, {freq[[i]], freq[[j]]}]/n;
       suppPT = supportCount[transactions, {freq[[i]], freq[[j]], $targetItem}]/n;
       conf = suppPT/suppP; lift = conf/actSupp;
       (* фильтр поддержки ПРАВИЛА (антецедент вместе с act), а не только
           антецедента - контракт ::usage MineRules (Support >= minSupport) *)
        If[suppPT >= minSupport && conf >= minConfidence && lift > 1,
         AppendTo[rules, <|"Antecedent" -> {freq[[i]], freq[[j]]},
            "Consequent" -> {$targetItem}, "Support" -> suppPT,
            "Confidence" -> conf, "Lift" -> lift|>]]],
     {i, Length[freq]}, {j, i + 1, Length[freq]}];
   (* сортировка по убыванию Lift, при равенстве по убыванию Support,
      далее по антецеденту (канонический порядок списков строк);
      SortBy с несколькими функциями и отрицанием числовых ключей —
      сверить по документации [6] на этапе прогонов *)
   SortBy[rules, {-#["Lift"] &, -#["Support"] &, #["Antecedent"] &}]];

(* Объединение обоих шагов + счётчики; при отказе шага — его $Failed *)
AssociationStudy[state_Association, minSupport_: 0.05, minConfidence_: 0.6] :=
   Module[{t, rules},
     t = Transactions[state];
     If[t === $Failed, Return[$Failed, Module]];
     rules = MineRules[t["Transactions"], minSupport, minConfidence];
     If[rules === $Failed, Return[$Failed, Module]];
     Join[t, <|"Rules" -> rules,
       "Counts" -> <|
         "TransactionCount" -> Length[t["Transactions"]],
         "ItemCount" -> Length[t["Items"]],
         "RuleCount" -> Length[rules]|>|>]];

End[];

EndPackage[];
