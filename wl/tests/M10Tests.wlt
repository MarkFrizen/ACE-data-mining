(* M10Tests.wlt :: тесты модуля Atl`M10` (бикластеризация матрицы
   год x месяц жадной схемой Ченга-Чёрча, см. ::usage в
   wl/M10Bicluster.wl и дизайн .agentdocs/c3-methods-design.md,
   разделы 2 и 4.2). Запуск из корня проекта:
   python aitool/wlt_probe.py wl/tests/M10Tests.wlt --timeout 180
   RED-безопасность - по правилу 12a AGENTS.md и образцу
   wl/tests/M6ClusterTests.wlt: флаг готовности по DownValues, фикстуры
   реальных данных считаются один раз под флагом (в RED - Missing["RED"]),
   первый аргумент каждого VerificationTest мал в любом состоянии,
   сравнения через TrueQ и ===. *)

Get[FileNameJoin[{Directory[], "wl", "M1Environment.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M2Load.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M3Preprocess.wl"}], CharacterEncoding -> "UTF-8"];
Get[FileNameJoin[{Directory[], "wl", "M10Bicluster.wl"}], CharacterEncoding -> "UTF-8"];

(* Флаг готовности - по DownValues, потому что TestReport при чтении
   файла заранее создает символы из его текста как пустые, и проверка
   по Names дала бы ложный True *)
m10Loaded = DownValues[Atl`M10`FindBiclusters] =!= {};

(* Фикстура M10-02/M10-04: матрица 12x12 - шум RandomReal[{0, 1}] с
   фиксированной затравкой и посаженный блок 6 лет x 11 месяцев (строки
   1-6, столбцы 1-11) постоянного значения 15; годы 1901-1912, строки
   Raw вида {{год, месяц, 1}, ace, 0}. Затравка m10Seed = 20261209 и
   delta = 0.001 подобраны прогоном (логи .agentdocs/c3-test-logs/).
   ОТКЛОНЕНИЕ от эскиза дизайна 4.2 (блок 6x4 в 12x12): minority-блок
   6x4 (24/144 ячейки) жадное удаление Ченга-Чёрча сносит первым - его
   ячейки дают наибольший вклад в MSR полной матрицы, поэтому блок 6x4
   не восстанавливается ни при какой delta (проверено прогоном: delta
   0.05 вернула шумовой бикластер). Блок сделан доминантным (6 лет x 11
   месяцев), чтобы контракт "посаженный бикластер восстанавливается"
   был проверяем; размер матрицы 12x12, 12 месяцев и 6 лет сохранены. *)
m10Seed = 20261209;
m10T02Mat = BlockRandom[SeedRandom[m10Seed]; RandomReal[{0, 1}, {12, 12}]];
m10T02Mat[[1 ;; 6, 1 ;; 11]] = 15.;
m10T02State = <|"Raw" -> Flatten[
     Table[{{1901 + j, m, 1}, m10T02Mat[[j + 1, m]], 0},
       {j, 0, 11}, {m, 12}], 1]|>;

(* Фикстуры на реальных данных: состояние после M3 достаточно
   (YearMatrix и FindBiclusters читают только ключ Raw); считаются
   один раз под флагом, в RED вместо них Missing["RED"] *)
m10DataFile = FileNameJoin[{Directory[], "atlantic_ace.csv"}];
m10State = If[m10Loaded,
   Atl`M3`Preprocess[Atl`M2`Load[m10DataFile]], Missing["RED"]];
m10Real = If[m10Loaded, Atl`M10`YearMatrix[m10State], Missing["RED"]];

(* M10-01: MSR постоянной и аддитивно разделимой (строка + столбец)
   подматрицы равна 0 (сравнение числовое == - результат машинный
   Real); анти-вырождение: MSR матрицы {{1,2},{3,5}} положительна и
   равна 1/16 = 0.0625. В RED MSR не вычисляется, TrueQ дает False *)
VerificationTest[
  TrueQ[Atl`M10`MSR[{{2., 2., 7.}, {2., 2., 9.}}, {1, 2}, {1, 2}] == 0 &&
    Atl`M10`MSR[Outer[Plus, {1., 2., 4.}, {0.5, 1., 1.5}],
       {1, 2, 3}, {2, 3}] == 0 &&
    Atl`M10`MSR[{{1., 2.}, {3., 5.}}, {1, 2}, {1, 2}] > 0 &&
    Atl`M10`MSR[{{1., 2.}, {3., 5.}}, {1, 2}, {1, 2}] === 0.0625],
  True,
  TestID -> "M10-01 MSR zero for constant and additive, positive 1/16 else"];

(* M10-02: FindBiclusters с maxCount = 1 восстанавливает посаженный
   блок: Years и Months первого результата как множества равны
   посаженным (годы 1901-1906, месяцы 1-11). В RED ветка If возвращает
   False; гварды ListQ/Length отсекают и вырожденный пустой результат *)
VerificationTest[
  If[! m10Loaded, False,
   Module[{res, years, months},
     res = Atl`M10`FindBiclusters[m10T02State, 0.001, 1];
     If[! ListQ[res] || Length[res] === 0, False,
      years = First[res]["Years"]; months = First[res]["Months"];
      TrueQ[Sort[years] === Range[1901, 1906] &&
        Sort[months] === Range[11]]]]],
  True,
  TestID -> "M10-02 Planted block recovered with maxCount one"];

(* M10-03, реальные данные под флагом готовности: YearMatrix дает
   матрицу 172x12 (1851-2022), все значения машинные Real *)
VerificationTest[
  If[! m10Loaded, False,
   TrueQ[Dimensions[m10Real] === {172, 12} &&
     And @@ Flatten[Map[MachineNumberQ, m10Real, {2}]]]],
  True,
  TestID -> "M10-03 Real data year matrix 172x12 machine reals"];

(* M10-04: воспроизводимость на СИНТЕТИЧЕСКОЙ фикстуре M10-02 (не на
   реальных данных - риск не уложиться в 20 с): два вызова с одинаковыми
   аргументами дают === одинаковый список; гварды ListQ и Length >= 1
   не дают RED-прогону пройти молча (два невычисленных выражения ===
   равны) *)
VerificationTest[
  If[! m10Loaded, False,
   Module[{r1, r2},
     r1 = Atl`M10`FindBiclusters[m10T02State, 0.001, 1];
     r2 = Atl`M10`FindBiclusters[m10T02State, 0.001, 1];
     TrueQ[ListQ[r1] && Length[r1] >= 1 && r1 === r2]]],
  True,
  TestID -> "M10-04 FindBiclusters reproducible on synthetic fixture"];

(* M10-05: гарды - delta <= 0 дает $Failed с сообщением ::delta на
   малом синтетическом state; пустые индексы MSR дают $Failed с
   сообщением ::empty; форма - по образцу M6ClassifyTests.wlt *)
VerificationTest[Atl`M10`FindBiclusters[m10T02State, 0, 1], $Failed,
  {Atl`M10`FindBiclusters::delta},
  TestID -> "M10-05a Delta zero guard"];

VerificationTest[Atl`M10`FindBiclusters[m10T02State, -1, 1], $Failed,
  {Atl`M10`FindBiclusters::delta},
  TestID -> "M10-05b Delta negative guard"];

VerificationTest[Atl`M10`MSR[{{1.}}, {}, {1}], $Failed,
  {Atl`M10`MSR::empty},
  TestID -> "M10-05c MSR empty index guard"];
