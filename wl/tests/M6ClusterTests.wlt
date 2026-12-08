(* M6ClusterTests.wlt :: тесты модуля Atl`M6` (кластеризация лет
   методом k-средних, функция штрафа, локоть, серия seed-прогонов - см.
   ::usage ClusterYears в wl/M6Models.wl). Запуск из корня проекта:
   python aitool/wlt_probe.py wl/tests/M6ClusterTests.wlt --timeout 180 *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M4Split.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M6Models.wl"}], CharacterEncoding -> "UTF-8"];

(* Флаг готовности - по DownValues, потому что TestReport при чтении
   файла заранее создает символы из его текста как пустые, и проверка
   по Names дала бы ложный True *)
m6kLoaded = DownValues[Atl`M6`ClusterYears] =!= {};

(* Фикстуры на реальных данных: состояние после M3 достаточно (метод
   описательный, ClusterYears читает только ключ Raw); считаются один
   раз под флагом, в RED вместо них Missing["RED"] *)
m6kDataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m6kState = If[m6kLoaded,
   Atl`M3`Preprocess[Atl`M2`Load[m6kDataFile]],
   Missing["RED"]];
m6kReal = If[m6kLoaded, Atl`M6`ClusterYears[m6kState], Missing["RED"]];

(* Контрольный пример: 18 лет, три годовых профиля A/B/C по 6 повторений
   (A - активность в июле-августе, B - в сентябре-октябре, C - ровно
   низкая); hd произвольные, ClusterYears читает только ACE; значения
   машинные (Real), потому что KMeans с явной DistanceFunction
   отказывается работать на точных целых данных (тип {Expression}) *)
m6kProfiles = {{0., 0., 0., 0., 0., 0., 20., 25., 0., 0., 0., 0.},
   {0., 0., 0., 0., 0., 0., 0., 0., 20., 25., 0., 0.},
   ConstantArray[1., 12]};
m6kSyn = <|"Raw" -> Flatten[Table[
     Table[{{1971 + j, m, 1}, m6kProfiles[[1 + Mod[j, 3]]][[m]], 0},
       {m, 12}], {j, 0, 17}], 1]|>;

(* M6K-01: три разделимых профиля дают три кластера; нумерация меток
   у k-средних произвольна, поэтому разбиение сравнивается с каноническим
   без перенумерации - по матрицам со-кластерности Outer[Equal, ...]
   (нормализация Ordering[Ordering[...]] для повторных меток дает числа
   с пропусками 1, 3, 5 и канону не равна даже при совпадении разбиений);
   в RED функция не вычисляется, сравнения дают False *)
VerificationTest[
  Module[{r, labels, canon},
    r = Atl`M6`ClusterYears[m6kSyn, {3}, 1];
    labels = r["Clusters"][3];
    canon = Table[1 + Mod[j, 3], {j, 0, 17}];
    TrueQ[Length[Union[labels]] === 3 &&
      Outer[Equal, labels, labels] === Outer[Equal, canon, canon]]],
  True,
  TestID -> "M6K-01 Three separable profiles give three clusters"];

(* M6K-02: воспроизводимость серии seed - два вызова с одинаковыми
   аргументами дают === одинаковый результат целиком; в RED ветка If
   возвращает False *)
VerificationTest[
  If[! m6kLoaded, False,
   TrueQ[Atl`M6`ClusterYears[m6kState, {3}, 2] ===
     Atl`M6`ClusterYears[m6kState, {3}, 2]]],
  True,
  TestID -> "M6K-02 Seed series reproducible"];

(* M6K-03: реальные данные 172 лет x 12 месяцев: четыре ключа результата,
   семь значений k, метки первого прогона длины 172 с k различными
   значениями, Жаккар в диапазоне 0..1, штраф положителен, локоть в
   диапазоне 2..8; хотя бы одна пара прогонов дает несовпадающие
   разбиения (Жаккар < 1) - иначе серия seed вырождена, без явного
   RandomSeeding KMeans детерминирован и тест проходил бы молча;
   в RED ветка If возвращает False *)
VerificationTest[
  If[! m6kLoaded, False,
   Module[{ks},
    ks = Keys[m6kReal["Penalty"]];
    TrueQ[Keys[m6kReal] === {"Penalty", "ElbowK", "Clusters", "Spread"} &&
      Length[ks] === 7 &&
      And @@ Table[
        Length[m6kReal["Clusters"][k]] === 172 &&
         Length[Union[m6kReal["Clusters"][k]]] === k &&
         0 <= m6kReal["Spread"][k] <= 1 &&
         m6kReal["Penalty"][k]["Mean"] > 0, {k, ks}] &&
      AnyTrue[Values[m6kReal["Spread"]], # < 1 &] &&
      2 <= m6kReal["ElbowK"] <= 8]]],
  True,
  TestID -> "M6K-03 Real data 172 years x 12 months"];

(* M6K-04: средний штраф не возрастает с ростом k; выборка всех Mean -
   через Part (assoc[All, ...] скобочным вызовом дает Missing[KeyAbsent]);
   монотонность среднего штрафа по k - эмпирическое свойство этих данных
   и серии seed, а не гарантия алгоритма k-средних; в RED ветка If
   возвращает False *)
VerificationTest[
  If[! m6kLoaded, False,
   TrueQ[OrderedQ[-m6kReal["Penalty"][[All, "Mean"]]]]],
  True,
  TestID -> "M6K-04 Penalty decreases with k"];
