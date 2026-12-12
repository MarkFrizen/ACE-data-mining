(* M10Bicluster.wl :: Atl`M10` — бикластеризация матрицы «год x месяц» (ACE)
   жадной схемой Ченга-Чёрча по среднеквадратичному остатку (MSR); находка
   F-05 (бикластеризация и мультимодальная кластеризация особо отмечены МУ
   [1], с. 8, в ПЗ не упоминались). Матрица 172x12 строится из ключа Raw тем
   же способом, что приватная yearMatrix Atl`M6 (та недоступна извне),
   значения — машинные Real. Локальные паттерны: бикластер = подмножество
   лет x подмножество месяцев с согласованным поведением; в отличие от
   k-средних M6 бикластеры группируют строки И столбцы одновременно и могут
   пересекаться. Модуль читает только ключ Raw, ничего в состоянии не меняет
   и не вызывает другие модули. Единственная стохастика — маскирование
   найденного бикластера случайными значениями перед поиском следующего,
   с явной затравкой SeedRandom внутри BlockRandom: при одинаковых
   аргументах результат одинаков.
   Загрузка: Get[..., CharacterEncoding -> "UTF-8"] (кириллица в литералах).
   ЧЕРНОВИК: не тестировался, ожидает VPN. Wolfram-прогоны не выполнялись. *)

BeginPackage["Atl`M10`"];

Atl`M10`YearMatrix::usage = "Atl`M10`YearMatrix[state] строит из state[Raw] матрицу год x месяц значений ACE: строки — годы в порядке первого вхождения (GatherBy по году даты), столбцы — 12 месячных значений года; значения приводятся к машинным Real через N (для полного ряда 1851–2022 размер 172x12). Построение повторяет приватную yearMatrix модуля Atl`M6, недоступную извне. Читается только ключ Raw; не-ассоциация остаётся невычисленной; форма строк не проверяется.";

Atl`M10`MSR::usage = "Atl`M10`MSR[mat, rows, cols] возвращает mean squared residue (MSR) подматрицы матрицы mat по индексам строк rows и столбцов cols: H(I, J) = (1/(|I| |J|)) * Сумма (a_ij - a_iJ - a_Ij + a_IJ)^2, где a_iJ — среднее строки i по столбцам J, a_Ij — среднее столбца j по строкам I, a_IJ — общее среднее подматрицы. Значение — машинное Real; MSR постоянной и аддитивно разделимой (строка + столбец) подматрицы равна 0. Пустой список rows или cols даёт $Failed с сообщением Atl`M10`MSR::empty; mat, не являющийся прямоугольной матрицей (MatrixQ), остаётся невычисленным.";

Atl`M10`FindBiclusters::usage = "Atl`M10`FindBiclusters[state, delta, maxCount: 5, minRows: 5, minCols: 3] выполняет бикластеризацию матрицы Atl`M10`YearMatrix[state] жадной схемой Ченга-Чёрча: начиная с полной матрицы, итеративно удаляется строка или столбец с наибольшим вкладом в MSR, пока MSR не станет <= delta либо очередной шаг не начнёт нарушать минимальные размеры (minRows строк, minCols столбцов); затем жадно добавляются строки и столбцы, не выводящие MSR за delta. Найденная подматрица маскируется случайными значениями из диапазона данных (SeedRandom[20261208 + j] внутри BlockRandom, где j — номер бикластера), и поиск повторяется; возвращается список не более maxCount ассоциаций с ключами Years (номера годов по Raw), Months (номера месяцев 1..12), MSR (машинное Real) и Volume (число ячеек |I| |J|). Бикластеры могут пересекаться; серия останавливается по maxCount либо по невозможности набрать минимальные размеры. Обязательный параметр delta — порог MSR без значения по умолчанию: масштаб подбирается экспериментально (месячные ACE в диапазоне 0..~174); при delta <= 0 — $Failed с сообщением Atl`M10`FindBiclusters::delta, нечисловой delta остаётся невычисленным. Детерминизм: при одинаковых аргументах результат одинаков (явная затравка SeedRandom внутри BlockRandom). Читается только ключ Raw.";

Begin["`Private`"];

(* Сообщения по-русски (правило 11 AGENTS.md) *)
Atl`M10`MSR::empty = "Списки индексов строк и столбцов не должны быть пустыми.";
Atl`M10`FindBiclusters::delta = "Порог delta должен быть положительным числом; получено `1`. Масштаб порога подбирается экспериментально (сетка delta, компромисс объём/MSR).";

(* Матрица год x месяц из Raw: те же операции, что у приватной yearMatrix
   Atl`M6 (GatherBy по году, значения ace — [[2]] строк), плюс N: значения
   должны быть машинными Real (KMeans и численные схемы не работают
   на точных числах, см. комментарий yearMatrix в M6Models.wl) *)
YearMatrix[state_Association] :=
   N[GatherBy[state["Raw"], #[[1, 1]] &][[All, All, 2]]];

(* Матрица остатков подматрицы: a_ij - a_iJ - a_Ij + a_IJ, где a_iJ —
   среднее строки i, a_Ij — среднее столбца j, a_IJ — общее среднее *)
residueMatrix[sub_] := Module[{rm, cm, mean},
   rm = Mean /@ sub;
   cm = Mean /@ Transpose[sub];
   mean = Mean[Flatten[sub]];
   Table[sub[[i, j]] - rm[[i]] - cm[[j]] + mean,
     {i, Length[sub]}, {j, Length[First[sub]]}]];

(* MSR подматрицы: средний квадрат элементов матрицы остатков;
   постоянная и аддитивно разделимая (строка + столбец) подматрица даёт 0 *)
msrOfSub[sub_] := N[Mean[(Flatten[residueMatrix[sub]])^2]];

(* MSR подматрицы по индексам строк/столбцов исходной матрицы *)
MSR[mat_?MatrixQ, rows_List, cols_List] := Module[{sub},
   If[rows === {} || cols === {},
     Message[Atl`M10`MSR::empty]; Return[$Failed, Module]];
   sub = mat[[rows, cols]];
   msrOfSub[sub]];

(* Жадное выделение одного бикластера (Ченг-Чёрч). Фаза удаления: пока
   MSR > delta, удаляется строка/столбец с наибольшим среднеквадратичным
   вкладом; удаление не должно нарушить минимальные размеры, при равенстве
   вкладов удаляется строка — выбор детерминирован. Фаза добавления:
   жадно добавляются строки/столбцы, не выводящие MSR за delta.
   Возвращает {индексы строк, индексы столбцов, MSR}. *)
extractOnce[mat_, delta_, minRows_, minCols_] := Module[
   {rowIdx = Range[Length[mat]], colIdx = Range[Length[First[mat]]],
    sub, resid, h, rowContr, colContr, posRow, posCol, maxRow, maxCol,
    added},
   (* фаза удаления *)
   While[True,
     sub = mat[[rowIdx, colIdx]];
     resid = residueMatrix[sub];
     h = Mean[(Flatten[resid])^2];
     If[! TrueQ[h > delta], Break[]];
     (* вклад строки/столбца в MSR: среднее КВАДРАТОВ остатков
        (d(i), d(j) по схеме Ченга-Чёрча), а не знаковое среднее *)
     rowContr = Mean /@ (resid^2);
     colContr = Mean /@ Transpose[resid^2];
     (* позиция кандидата на удаление: наибольший вклад; кандидат есть
        только если текущий размер строго больше минимального *)
     posRow = If[Length[rowIdx] > minRows, Last[Ordering[rowContr]], 0];
     posCol = If[Length[colIdx] > minCols, Last[Ordering[colContr]], 0];
     If[posRow === 0 && posCol === 0, Break[]];
     maxRow = If[posRow === 0, -Infinity, rowContr[[posRow]]];
     maxCol = If[posCol === 0, -Infinity, colContr[[posCol]]];
     If[maxRow >= maxCol,
       rowIdx = Delete[rowIdx, posRow],
       colIdx = Delete[colIdx, posCol]]];
   (* фаза добавления: до неподвижной точки добавляем строку/столбец,
      если MSR расширенной подматрицы не выходит за delta *)
   added = True;
   While[added,
     added = False;
     Do[If[! MemberQ[rowIdx, r] &&
         TrueQ[msrOfSub[mat[[Sort[Append[rowIdx, r]], colIdx]]] <= delta],
       AppendTo[rowIdx, r]; rowIdx = Sort[rowIdx]; added = True],
       {r, Range[Length[mat]]}];
     Do[If[! MemberQ[colIdx, c] &&
         TrueQ[msrOfSub[mat[[rowIdx, Append[colIdx, c]]]] <= delta],
       AppendTo[colIdx, c]; colIdx = Sort[colIdx]; added = True],
       {c, Range[Length[First[mat]]]}]];
   {rowIdx, colIdx, msrOfSub[mat[[rowIdx, colIdx]]]}];

(* Маскирование найденного бикластера случайными значениями, равномерными
   в диапазоне данных текущей матрицы (протокол Ченга-Чёрча для поиска
   следующего бикластера); детерминизм — явная затравка SeedRandom[seed]
   внутри BlockRandom: BlockRandom локализует генератор случайных чисел
   и не трогает глобальное состояние *)
maskBlock[mat_, rowIdx_, colIdx_, seed_] := Module[{m2 = mat, lo, hi},
   lo = Min[mat]; hi = Max[mat];
   m2[[rowIdx, colIdx]] =
     BlockRandom[SeedRandom[seed];
       RandomReal[{lo, hi}, {Length[rowIdx], Length[colIdx]}]];
   m2];

(* Серия бикластеров: выделение, запись результата, маскирование, повтор;
   остановка — по maxCount либо невозможности набрать минимальные размеры *)
FindBiclusters[state_Association, delta_?NumericQ, maxCount_Integer: 5,
    minRows_Integer: 5, minCols_Integer: 3] := Module[
   {mat, years, work, out = {}, j, found},
   If[! TrueQ[delta > 0],
     Message[Atl`M10`FindBiclusters::delta, delta];
     Return[$Failed, Module]];
   mat = YearMatrix[state];
   (* годы строк матрицы: первый элемент даты первой строки каждой группы
      GatherBy (тот же порядок строк, что у YearMatrix) *)
   years = GatherBy[state["Raw"], #[[1, 1]] &][[All, 1, 1, 1]];
   work = mat;
   While[Length[out] < maxCount,
     j = Length[out] + 1;
     found = extractOnce[work, delta, minRows, minCols];
     (* невозможность набрать минимальные размеры — остановка серии *)
     If[Length[found[[1]]] < minRows || Length[found[[2]]] < minCols,
       Break[]];
     AppendTo[out, <|"Years" -> years[[found[[1]]]],
        "Months" -> found[[2]], "MSR" -> found[[3]],
        "Volume" -> Length[found[[1]]]*Length[found[[2]]]|>];
     (* следующему поиску найденный паттерн разрушается маскированием *)
     work = maskBlock[work, found[[1]], found[[2]], 20261208 + j]];
   out];

End[];

EndPackage[];
