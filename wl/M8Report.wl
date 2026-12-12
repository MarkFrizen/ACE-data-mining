(* M8Report.wl :: Atl`M8` — визуализация, таблицы раздела 3,
   интерактивный notebook и экспорт JSON со строковыми ключами.
   Вход — state после Atl`M7`Evaluate, дополненный в Run.wl ключами
   "LT" (протокол Atl`M5`RunLT) и "WalkForward" (Atl`M7`WalkForward);
   обученные модели читаются из state["Models"], плоские метрики — из
   state["Metrics"].
   Функции описательной ветви C-3 (AssociationTable, BiclusterTable,
   BiclusterPlot) читают дополнительно ключи "Association" (результат
   Atl`M9`AssociationStudy) и "Biclusters" (ассоциация Delta, MaxCount,
   MinRows, MinCols, Biclusters; каждый бикластер несет флаг Degenerate).
   Figures[state, outdir] строит шесть рисунков 3.1–3.6 в PNG и SVG
   (12 файлов с фиксированными именами); Tables[state, outdir] — семь
   таблиц 3.1–3.6 и 3.9 в Markdown и CSV (14 файлов); ReportNotebook[
   state, path] записывает интерактивный Report.nb штатным
   Export[..., "NB"] с встроенными данными atlData.
   Тетрадное выражение пишется как System`Notebook: контекст пакета
   стоит раньше System` в $ContextPath, поэтому голое Notebook внутри
   пакета разрешается в Atl`M8`Notebook — рекурсивный вызов и
   не-тетрадь на выходе (факт первого прогона 04.12.2026,
   Notebook::shdw); потому публичный символ переименован в
   ReportNotebook.
   ExportJSON[data, path] рекурсивно приводит ключи ассоциаций к
   строкам и числовые листья — к машинным вещественным с
   восстановлением целых (подробности у m8jsonVal ниже и в
   ::usage); штатный Export[..., "JSON"] отклоняет ассоциации с
   нестроковыми ключами (Export::jsonassockeynstr) и точные
   символьные числа (Export::jsonstrictencoding), оставляя файл
   пустым; файл используется Run.wl для env/qc/metrics/repro.json и
   будет использоваться Perf.wl (в ветви C-3 — для association.json и
   biclusters.json).
   Описательная ветвь C-3 (ассоциативные правила и бикластеры, в
   метрики прогноза не входит): AssociationTable[state, outdir] пишет
   таблицу правил association_rules (Markdown и CSV; в Markdown
   Support, Confidence и Lift — фиксированной формой с четырьмя
   знаками после точки), BiclusterTable[state, outdir] — таблицу
   бикластеров biclusters (Markdown и CSV; число лет, месяцы, MSR с
   тремя знаками, объем, флаг «Вырожден»), BiclusterPlot[state,
   outdir] — рисунок главного бикластера bicluster_main (PNG и SVG,
   матрица год x месяц). В Run.wl эти файлы пишутся в wl/out. При
   отсутствии нужного ключа состояния функция возвращает $Failed с
   сообщением вида AssociationTable::nokey.
   Представление входа моделей: K1, K2["Model"]
   и Predict обучены на НЕнормализованных признаках — им подаются
   векторы из Features (test-строки по Split Test, столбцы по
   Atl`M4`FeatureColumns[], машинные Real); ANN обучена на TestNorm и
   в M8 не вызывается — RMSE/MAE по окнам берутся из ключей
   Metrics/WalkForward. Порядок test-строк в Features и TestNorm
   одинаковый.
   Каталог outdir не создается (его создает Run.wl); файлы
   перезаписываются. Подписи рисунков, заголовки таблиц и тексты
   notebook — русские, имена моделей и метрик
   (K1, K2, RMSE, ElbowK, …) сохраняются как есть. Тексты ::usage
   русские; кодировка UTF-8 без BOM, переводы строк LF; каждый Get —
   с CharacterEncoding -> "UTF-8". Markdown и CSV пишутся в UTF-8. *)

BeginPackage["Atl`M8`"];

Atl`M8`Figures::usage = "Figures[state, outdir] строит шесть рисунков раздела 3 по состоянию state (после Atl`M7`Evaluate, дополненному ключами LT и WalkForward) и записывает их в каталог outdir в форматах PNG и SVG: 3.1_forecast_test (наблюдаемый ACE тестового периода, прогнозы регрессии МНК и сезонной наивной базы, точками — прогноз ARMA на первые 12 test-месяцев; легенда под графиком), 3.2_confusion_k1 и 3.3_confusion_k2 (матрицы ошибок классификаторов K1 и K2, на осях — номера классов), 3.4_elbow (средний штраф кластеризации по числу кластеров k), 3.5_cluster_profiles (средние месячные профили кластеров при ElbowK), 3.6_wf_metrics (RMSE моделей по трем окнам walk-forward, по оси окон — периоды тест-блоков). Возвращает список из 12 путей созданных файлов.";

Atl`M8`Tables::usage = "Tables[state, outdir] строит семь таблиц раздела 3 по состоянию state и записывает их в каталог outdir в форматах Markdown и CSV: 3.1_qc_passport (паспорт данных из Atl`M2`StructuralQC и Stats), 3.2_lt_protocol (протокол LT-01…LT-08 из ключа LT), 3.3_metrics_classification (метрики K1, K2 и мажоритарной базы), 3.4_metrics_regression (RMSE, MAE и объемы выборки всех регрессий и баз), 3.5_clusters (средний штраф, SD штрафа и Жаккар разбиений по k, а также размеры кластеров при ElbowK отдельным блоком), 3.6_wf_metrics (метрики по трем окнам walk-forward и агрегаты Mean/SD), 3.9_reproducibility (результат проверки воспроизводимости из wl/out/repro.json; при отсутствии файла — строка «второй прогон не выполнялся»). Возвращает список из 14 путей созданных файлов.";

Atl`M8`ReportNotebook::usage = "ReportNotebook[state, path] записывает интерактивный отчет по пути path: ячейка Title, ячейка Text с пояснением, ячейка Input со встроенными данными atlData (годы, месячные ACE, прогноз регрессии МНК по тестовым годам, профили кластеров для k из кривой кластеризации) и две ячейки Input с Manipulate — выбор года (BarChart месячных ACE и, для тестовых лет, прогноз регрессии рядом) и выбор числа кластеров (средние месячные профили кластеров). Данные встраиваются в notebook, поэтому после вычисления ячеек он работает автономно, без загрузки пакетов и CSV. Возвращает path.";

Atl`M8`ExportJSON::usage = "ExportJSON[data, path] рекурсивно заменяет ключи ассоциаций на строки (KeyMap[ToString] на всех уровнях) и записывает data в файл path в формате JSON. Нужен потому, что штатный Export[..., \"JSON\"] отклоняет ассоциации с нестроковыми ключами (Export::jsonassockeynstr: номера окон walk-forward, k в кривых кластеризации, месяцы в Monthly) и оставляет файл пустым. Все числовые листья перед записью приводятся к машинным вещественным (N): JSON не принимает точные символьные числа вроде Sqrt[2] или корней StandardDeviation (Export::jsonstrictencoding). Значения Infinity, -Infinity и Indeterminate заменяются строками \"Infinity\", \"-Infinity\" и \"Indeterminate\": в JSON нет бесконечностей, а MetricsDiff помечает структурное расхождение двух прогонов значением MaxAbsDiff -> Infinity (файл repro.json). Целые значения после N-конверсии восстанавливаются (Round для машинных вещественных с нулевой дробной частью, Mod[r, 1] == 0; IntegerQ на них дает False - головы Real), чтобы в JSON они оставались целыми: N.Test, K2.L, Runs. Возвращает path.";

Atl`M8`ResidualsPlot::usage = "ResidualsPlot[state, outdir] строит гистограмму остатков ACE (наблюдаемый ace test-строк минус прогноз регрессии МНК из Models) по состоянию state (после Atl`M7`Evaluate) и записывает рисунок 3.8_residuals_hist в каталог outdir в форматах PNG и SVG; подписи по-русски. Возвращает список из 2 путей созданных файлов.";

Atl`M8`PerfPlot::usage = "PerfPlot[perf, outdir] строит дважды логарифмический график среднего времени шести операций конвейера (load, aggregate, features, kmeans, classify, predict) от размера хронологического префикса n по данным perf — ассоциации с ключами Sizes (список n), Repeats, Time (Time[op][n] — среднее время в секундах) и Slope (Slope[op] — показатель степени α аппроксимации log t = a + α log n) — и записывает рисунок 3.7_perf_time_vs_n в каталог outdir в форматах PNG и SVG; легенда — русские названия операций. Показатели степени α приводятся только в таблице 3.7_perf: шесть оценок в заголовке не помещаются в ширину рисунка. Возвращает список из 2 путей созданных файлов.";

Atl`M8`PerfTable::usage = "PerfTable[perf, outdir] записывает таблицу 3.7_perf хронометража (по одной строке на пару операция–n: русское название операции, n, среднее время в миллисекундах, показатель степени α) в каталог outdir в форматах Markdown и CSV; в MD время печатается фиксированной формой с тремя знаками после точки, в CSV — то же число машинным вещественным без обертки, целые сохраняются. Возвращает список из 2 путей созданных файлов.";

Atl`M8`PerfMeasure::usage = "PerfMeasure[sizes, repeats] хронометрирует шесть операций конвейера (load, aggregate, features, kmeans, classify, predict) на хронологических префиксах n из списка sizes целых: строит входы (префикс Raw полного конвейера M2–M3, граница — год строки Floor[0.7 n], признаки Split->Features->Normalize, матрица лет Partition[ace, 12] из машинных Real, временный CSV префикса в $TemporaryDirectory с заголовком исходного файла), выполняет repeats повторов каждой операции — каждый с SeedRandom[Atl`M1`Seed] и AbsoluteTiming[…][[1]] — и усредняет. Каждая операция перед замером выполняется один раз пробно на наименьшем n: если результат $Failed или Failure, печатается PerfMeasure::opfailed и возвращается $Failed. Возвращает <|Sizes, Repeats, Time, Slope|>: Time[op] — ассоциация с целочисленными ключами n из sizes и средними временами, Slope[op] — наклон лог-лог аппроксимации LinearModelFit (log t = a + α log n). Если какой-то наклон не числовой, печатается PerfMeasure::slope для каждой такой операции и возвращается $Failed. Временные CSV (имена содержат $ProcessID) удаляются в конце; возвращает perf, пригодные для PerfPlot, PerfTable и ExportJSON.";

Atl`M8`AssociationTable::usage = "AssociationTable[state, outdir] записывает таблицу ассоциативных правил описательной ветви C-3 по ключу Association состояния state (результат Atl`M9`AssociationStudy) в каталог outdir в форматах Markdown и CSV: association_rules.md и association_rules.csv с колонками «№», «Антецедент», «Консеквент», «Support», «Confidence», «Lift». Строки — все правила в порядке модуля M9 (по убыванию Lift); антецедент и консеквент — списки имен элементов, в ячейку идут через запятую. В Markdown Support, Confidence и Lift печатаются фиксированной формой с четырьмя знаками после точки, в CSV — машинными вещественными без обертки, номер правила остается целым. Каталог outdir не создается, файлы перезаписываются. При отсутствии ключа Association возвращается $Failed с сообщением AssociationTable::nokey. Возвращает список из 2 путей созданных файлов.";

Atl`M8`BiclusterTable::usage = "BiclusterTable[state, outdir] записывает таблицу бикластеров описательной ветви C-3 по ключу Biclusters состояния state (ассоциация с ключами Delta, MaxCount, MinRows, MinCols, Biclusters, как в Run.wl) в каталог outdir в форматах Markdown и CSV: biclusters.md и biclusters.csv с колонками «№», «Лет», «Месяцы», «MSR», «Объём», «Вырожден». «Лет» — число лет бикластера (полные списки годов остаются в biclusters.json), «Месяцы» — номера месяцев через запятую, «Вырожден» — флаг Degenerate бикластера (в Markdown «да»/«нет», в CSV True/False). В Markdown MSR печатается фиксированной формой с тремя знаками после точки, в CSV — машинным вещественным без обертки. Строки — все бикластеры в порядке модуля M10. Каталог outdir не создается, файлы перезаписываются. При отсутствии ключа Biclusters возвращается $Failed с сообщением BiclusterTable::nokey. Возвращает список из 2 путей созданных файлов.";

Atl`M8`BiclusterPlot::usage = "BiclusterPlot[state, outdir] строит по состоянию state рисунок главного бикластера (первый, самый крупный элемент списка Biclusters): подматрица год x месяц матрицы Atl`M10`YearMatrix[state], ограниченная годами и месяцами бикластера (номера годов переводятся в номера строк по порядку лет ключа Raw), и записывает рисунок bicluster_main в каталог outdir в форматах PNG и SVG. Подписи русские: заголовок с числом лет, числом месяцев и MSR главного бикластера, по осям — «Год» (метки лет с шагом около десяти) и «Месяц» (номера месяцев бикластера). Стохастики нет. Каталог outdir не создается, файлы перезаписываются. При отсутствии ключа Biclusters или Raw возвращается $Failed с сообщением BiclusterPlot::nokey. Возвращает список из 2 путей созданных файлов.";

Begin["`Private`"];

(* --- общий вход моделей --- *)

(* тестовые строки, их векторы признаков и прогноз Predict: один
   помощник для Figures и ReportNotebook; векторы ненормализованные —
   из Features (K1, K2["Model"] и Predict
   обучены на исходных признаках), порядок столбцов по контракту
   Atl`M4`FeatureColumns[], значения — машинные Real *)
m8testPred[state_] := Module[{rows, vecs},
   rows = Normal[state["Features"]][[state["Split"]["Test"]]];
   vecs = N[Lookup[#, Atl`M4`FeatureColumns[]]] & /@ rows;
   <|"Rows" -> rows, "Vecs" -> vecs,
     "Pred" -> state["Models"]["Predict"][vecs]|>];

(* --- форматирование и запись таблиц --- *)

(* ячейка Markdown-таблицы: булевы значения — по-русски, целые числа
   без машинной точки; из текста удаляются только символы, ломающие
   таблицу Markdown (вертикальная черта, перенос), запятые и кавычки
   сохраняются — иначе свидетельства LT искажаются *)
m8cell[x_String] := StringReplace[x, {"|" -> "/", "\n" -> " "}];
m8cell[x_] := Which[
   x === True, "да",
   x === False, "нет",
   IntegerQ[x], ToString[x],
   NumericQ[x] && Mod[x, 1] != 0, ToString[N[x]],
   NumericQ[x], ToString[Round[x]],
   True, StringReplace[ToString[x, InputForm], {"|" -> "/", "\n" -> " "}]];

(* значение для CSV: точные рациональные и корни — в машинные
   вещественные (Export "CSV" иначе пишет p/q и Sqrt[...]), целые
   остаются целыми, прочее без изменений *)
m8csv[x_Integer] := x;
m8csv[x_?NumericQ] := N[x];
m8csv[x_] := x;

(* блок Markdown-таблицы: шапка, разделитель, строки ячеек *)
m8pipe[header_, rows_] := Join[
   {"| " <> StringRiffle[header, " | "] <> " |"},
   {"|" <> StringRiffle[ConstantArray["---", Length[header]], "|"] <> "|"},
   ("| " <> StringRiffle[m8cell /@ #, " | "] <> " |") & /@ rows];

(* месяц с ведущим нулем — для строки периода данных таблицы 3.1 *)
m8pad2[m_Integer] := If[m < 10, "0" <> ToString[m], ToString[m]];

(* запись одной таблицы в паре файлов .md и .csv в UTF-8; в MD ячейки
   форматируются (русские булевы, очистка черт), в CSV передаются
   исходные значения — Export["CSV"] квотирует строки сам *)
m8table[name_, header_, rows_, outdir_] :=
   Module[{md = FileNameJoin[{outdir, name <> ".md"}],
      csv = FileNameJoin[{outdir, name <> ".csv"}], st},
    st = OpenWrite[md, CharacterEncoding -> "UTF-8"];
    WriteString[st, StringRiffle[m8pipe[header, rows], "\n"] <> "\n"];
    Close[st];
    Export[csv, Map[m8csv, Prepend[rows, header], {2}], "CSV",
     CharacterEncoding -> "UTF-8"];
    {md, csv}];

(* компактное свидетельство записи LT: Short elирует только при
   рендеринге в OutputForm (InputForm оставляет обертку Short[...]
   невычисленной — факт первого GREEN-прогона); из строки удаляются
   вертикальные черты и стрелки правил " -> " (заменяются на "=" —
   MD-таблицы обязаны быть свободны от "->" по утверждению M8-02) *)
m8witness[ev_Association] :=
   StringRiffle[StringSplit[
     StringReplace[ToString[Short[ev, 2], OutputForm],
      {"|" -> "/", " -> " -> "="}]]];

(* краткие русские описания тестов протокола утечки (столбец «Тест»);
   записи state["LT"] описаний не несут (только ID, Pass, Evidence) *)
m8ltDesc = <|
   "LT-01" -> "лаговые столбцы равны x(t-k) из Raw",
   "LT-02" -> "roll_mean_3 использует значения не позже t-1",
   "LT-03" -> "возмущение будущего не меняет признаки",
   "LT-04" -> "нормализация построена только по train",
   "LT-05" -> "ряды TSAce/TSHD не экстраполируются",
   "LT-06" -> "cum_season накапливает сезон строго до t",
   "LT-07" -> "разбиение хронологическое",
   "LT-08" -> "белый список и каноничность признаков"|>;

(* строка таблицы 3.6: RMSE пяти моделей и Accuracy K1/K2 из
   источника d (Metrics окна либо агрегаты Mean/SD) с меткой lbl *)
m8wfRow[lbl_, d_] := Prepend[Join[
    Table[d[m <> ".RMSE"],
     {m, {"Predict", "ANN", "ARMA", "SeasonalNaive", "Climatology"}}],
    {d["K1.Accuracy"], d["K2.Accuracy"]}], lbl];

(* --- экспорт JSON со строковыми ключами --- *)

(* лист JSON-данных: ключи ассоциаций — строки (Export "JSON"
   отклоняет нестроковые ключи, Export::jsonassockeynstr); числовые
   листья — машинные вещественные (JSON не принимает точные
   символьные числа, Export::jsonstrictencoding), значения с нулевой
   дробной частью — целые (N.Test, K2.L, Runs); Infinity и
   Indeterminate — строками (в JSON нет бесконечностей, MetricsDiff
   дает MaxAbsDiff -> Infinity). Формы с правилами (`/. x_?NumericQ :>
   N[x]` и цепочки `/.` с /; - правилом) в WL 15.0.1 ведут себя
   неочевидно: N/Round оставались невычисленными, правило-условие
   съедало весь ReplaceAll, поэтому — чистое
   рекурсивное применение функции *)
m8jsonVal[v_Association] := KeyMap[ToString, Map[m8jsonVal, v]];
m8jsonVal[v_List] := Map[m8jsonVal, v];
m8jsonVal[v_] := Which[
   v === Infinity, "Infinity",
   v === -Infinity, "-Infinity",
   v === Indeterminate, "Indeterminate",
   NumericQ[v] && Abs[N[v]] < 10^12 && Mod[N[v], 1] == 0, Round[N[v]],
   NumericQ[v], N[v],
   True, v];

ExportJSON[data_, path_String] := Module[{res},
   res = Export[path, m8jsonVal[data], "JSON"];
   If[res === $Failed, $Failed, path]];

(* --- рисунки --- *)

(* экспорт графика в паре PNG+SVG с фиксированным именом; PNG-экспортер
   спотыкается о внутренние метаданные графиков (Export::unsmeta, 3
   сообщения в прогоне Run.wl), файлы при этом валидны — глушится
   только это сообщение; SVG экспортируется тихо *)
m8plot[name_, g_, outdir_] :=
   Module[{base = FileNameJoin[{outdir, name}]},
    Quiet[Export[base <> ".png", g], Export::unsmeta];
    Export[base <> ".svg", g];
    {base <> ".png", base <> ".svg"}];

(* русские названия шести операций хронометража (легенда PerfPlot и
   колонка «Операция» таблицы 3.7_perf); ключи perf — латинские *)
m8perfNames = <|
   "load" -> "Загрузка CSV",
   "aggregate" -> "Агрегирование по годам",
   "features" -> "Признаки и нормализация",
   "kmeans" -> "Кластеризация (KMeans)",
   "classify" -> "Классификация K1",
   "predict" -> "Регрессия (МНК)"|>;

(* гистограмма остатков ResidualsPlot; Quiet — как в Figures:
   ПОСТРОЕНИЕ графиков в headless-ядре печатает
   FrontEndObject::notavail независимо от Quiet на экспорте (факт
   прогонов), файл при этом валиден *)
m8resHist[res_] :=
   Quiet[Histogram[res,
     PlotLabel -> "Остатки регрессии (МНК) на контрольной выборке",
     Frame -> True,
     FrameLabel -> {"Остаток ACE", "Число месяцев"},
     ImagePadding -> {{55, 10}, {45, 20}}],
    FrontEndObject::notavail];

(* Figures целиком под Quiet по одному имени сообщения:
   FrontEndObject::notavail печатается в headless-ядре при
   ПОСТРОЕНИИ графиков (DateListPlot/MatrixPlot/LineLegend), а не при
   экспорте — доказано прогонами: сообщения возникали на
   ~85% времени преамбулы независимо от Quiet на экспортах PNG/SVG и
   NB, файлы при этом валидны; остальные сообщения (например,
   ::missing) остаются громкими *)
Figures[state_Association, outdir_] := Quiet[Module[{raw, testIdx, testRows, dates, yAce, tp, rowsF, acts,
      labels2, pred, sn, arma, armaDates, testYears, cm1, cm2, cls1,
      cls2, tk1, tk2, cl, elbowK, kLabels, yearsMat, clusterIDs,
      profiles, wf, ticksW, g1, g2, g3, g4, g5, g6},
    raw = state["Raw"];
    testIdx = state["Split"]["Test"];
    testRows = raw[[testIdx]];
    dates = {#[[1, 1]], #[[1, 2]]} & /@ testRows;
    yAce = testRows[[All, 2]];
    tp = m8testPred[state];
    rowsF = tp["Rows"];
    acts = Lookup[#, "act"] & /@ rowsF;
    pred = tp["Pred"];
    sn = state["Models"]["Baselines"]["SeasonalNaive"];
    (* ARMA.Forecast — прогноз на первые 12 test-месяцев (сверка в
       M7: ErrorMetrics[y[[;; 12]], Forecast]), поэтому даты точек —
       первые 12 тестовых месяцев (1971), а не 12 после конца теста *)
    arma = state["Models"]["ARMA"]["Forecast"];
    armaDates = dates[[;; Length[arma]]];
    testYears = MinMax[testRows[[All, 1, 1]]];
    (* факт WL 15.0.1: ConfusionMatrix несет лишний нулевой столбец
       (число классов + 1; для K2 матрица 3x4 — проверено в прогоне
       оркестратором), он срезается Most *)
    cm1 = Most /@ ClassifierMeasurements[state["Models"]["K1"],
       Thread[tp["Vecs"] -> acts], "ConfusionMatrix"];
    labels2 = Atl`M6`ActivityClass[#[["ace"]], state["Models"]["K2"]["Thresholds"]] & /@ rowsF;
    cm2 = Most /@ ClassifierMeasurements[state["Models"]["K2"]["Model"],
       Thread[tp["Vecs"] -> labels2], "ConfusionMatrix"];
    (* порядок строк матрицы ошибок задает классификатор — подписи
       осей берутся из его Classes; свойства "ClassLabels" у
       ClassifierMeasurements в WL 15.0.1 нет (::elmntav); совпадение
       порядка со строками матрицы проверено пробником на реальных
       данных (суммы строк = численности классов в порядке Classes) *)
    cls1 = Information[state["Models"]["K1"], "Classes"];
    cls2 = Information[state["Models"]["K2"]["Model"], "Classes"];
    tk1 = Table[{j, ToString[cls1[[j]]]}, {j, Length[cls1]}];
    tk2 = Table[{j, ToString[cls2[[j]]]}, {j, Length[cls2]}];
    cl = state["Models"]["Cluster"];
    elbowK = cl["ElbowK"];
    kLabels = cl["Clusters"][elbowK];
    yearsMat = Partition[raw[[All, 2]], 12];
    clusterIDs = Union[kLabels];
    profiles = Table[Mean[Pick[yearsMat, kLabels, c]], {c, clusterIDs}];
    wf = state["WalkForward"];
    (* 3.1: три линии и точки ARMA; легенда — через Legended вокруг
       Show, потому что Show опцию PlotLegends отбрасывает (факт
       прогона: PNG без легенды) *)
    g1 = Legended[
      Show[
       DateListPlot[{Thread[{dates, yAce}], Thread[{dates, pred}],
         Thread[{dates, sn}]}, PlotStyle -> {Black, Blue, Orange}],
       DateListPlot[Thread[{armaDates, arma}], Joined -> False,
        PlotStyle -> {Red, AbsolutePointSize[5]}],
       PlotLabel -> "Наблюдаемый ACE и прогнозы, " <>
         ToString[testYears[[1]]] <> "–" <> ToString[testYears[[2]]],
       FrameLabel -> {"Дата", "ACE"},
       PlotRange -> All],
      Placed[LineLegend[{Black, Blue, Orange, Red},
        {"Наблюдаемый ACE", "Регрессия (МНК)", "Сезонная наивная",
         "Прогноз ARMA"}], Below]];
    (* строки матрицы — фактический класс
    (суммы строк равны численностям классов — оракул M6C-05), столбцы —
    предсказанный; в MatrixPlot 15.0.1 FrameLabel подписывает оси как
    {left, bottom} — на PNG строки получили «Прогноз», поэтому порядок
    изменён: левая подпись «Факт» (строки), нижняя «Прогноз» (столбцы) *)
     g2 = MatrixPlot[cm1, PlotLabel -> "Матрица ошибок K1",
      FrameLabel -> {"Факт", "Прогноз"},
      FrameTicks -> {{tk1, None}, {tk1, None}}];
    g3 = MatrixPlot[cm2, PlotLabel -> "Матрица ошибок K2",
      FrameLabel -> {"Факт", "Прогноз"},
      FrameTicks -> {{tk2, None}, {tk2, None}}];
    (* 3.4: средний штраф по k — простые пары {k, значение} *)
    g4 = ListLinePlot[
      Table[{k, cl["Penalty"][k]["Mean"]}, {k, Keys[cl["Penalty"]]}],
      PlotMarkers -> Automatic,
      Epilog -> {Red, AbsolutePointSize[7],
        Point[{elbowK, cl["Penalty"][elbowK]["Mean"]}],
        Text["локоть", {elbowK, cl["Penalty"][elbowK]["Mean"]},
         {0, 1.6}]},
      ImagePadding -> {{60, 15}, {12, 18}},
      PlotLabel -> "Метод локтя: средний штраф по числу кластеров",
      AxesLabel -> {"k", "Средний штраф"}];
    g5 = ListLinePlot[profiles, DataRange -> {1, 12},
      PlotRange -> All,
      PlotMarkers -> Automatic,
      PlotLegends -> LineLegend["Кластер " <> ToString[#] & /@ clusterIDs],
      PlotLabel -> "Средние месячные профили кластеров (k = " <>
        ToString[elbowK] <> ")",
      AxesLabel -> {"Месяц", "ACE"}];
    (* 3.6: RMSE пяти моделей по трем окнам скользящей ретроспективной
       проверки; по оси окон — периоды тест-блоков вместо номеров.
       PlotRange с запасом по краям: без него подпись первого окна (x = 1)
       обрезается левым краем изображения *)
    ticksW = Table[
      With[{w = wf["Windows"][i]},
       {i, ToString[w["TrainEnd"] + 1] <> "–" <> ToString[w["TestEnd"]]}], {i, 3}];
    g6 = ListLinePlot[
      Table[Thread[{Range[3],
        Table[wf["Windows"][i]["Metrics"][m <> ".RMSE"], {i, 3}]}],
       {m, {"Predict", "ANN", "ARMA", "SeasonalNaive", "Climatology"}}],
      PlotMarkers -> Automatic,
      PlotLegends -> Placed[LineLegend[
        {"Регрессия (МНК)", "ИНС", "ARMA", "Сезонная наивная",
         "Климатология"}], Below],
      PlotLabel -> "RMSE моделей по окнам" <> FromCharacterCode[10] <>
        "скользящей ретроспективной проверки",
      AxesLabel -> {"Окно", "RMSE"},
      PlotRange -> {{0.4, 3.6}, All},
      Ticks -> {ticksW, Automatic}];
    Join[
     m8plot["3.1_forecast_test", g1, outdir],
     m8plot["3.2_confusion_k1", g2, outdir],
     m8plot["3.3_confusion_k2", g3, outdir],
     m8plot["3.4_elbow", g4, outdir],
     m8plot["3.5_cluster_profiles", g5, outdir],
     m8plot["3.6_wf_metrics", g6, outdir]]],
   FrontEndObject::notavail];

(* --- таблицы --- *)

Tables[state_Association, outdir_] :=
   Module[{qc, stats, lt, metrics, cl, elbowK, kLabels, clusterIDs,
      wf, penRows, sizeRows, reproPath, md, st, csv35, t1, t2, t3, t4, t5,
      t6, t7},
    qc = Atl`M2`StructuralQC[state];
    stats = state["Stats"];
    lt = state["LT"];
    metrics = state["Metrics"];
    cl = state["Models"]["Cluster"];
    elbowK = cl["ElbowK"];
    kLabels = cl["Clusters"][elbowK];
    clusterIDs = Union[kLabels];
    wf = state["WalkForward"];
    (* 3.1: паспорт данных из StructuralQC и описательных статистик *)
    t1 = m8table["3.1_qc_passport", {"Показатель", "Значение"}, {
       {"Строк", qc["Rows"]},
       {"Столбцов", qc["Cols"]},
       {"Пропущенные ячейки ACE/HD", qc["Missing"]},
       {"Дубликаты дат", qc["Duplicates"]},
       {"SHA-256 файла", qc["Hash"]},
       {"SHA-256 совпадает с эталоном", qc["HashMatch"]},
       {"Период данных", ToString[qc["DateRange"][[1, 1]]] <> "-" <>
         m8pad2[qc["DateRange"][[1, 2]]] <> " – " <>
         ToString[qc["DateRange"][[2, 1]]] <> "-" <>
         m8pad2[qc["DateRange"][[2, 2]]]},
       {"Нулевые ACE", stats["ACE"]["Zeros"]},
       {"Доля нулевых ACE", stats["ACE"]["Zeros"]/qc["Rows"]},
       {"Среднее ACE", stats["ACE"]["Mean"]},
       {"Медиана ACE", stats["ACE"]["Median"]},
       {"SD ACE", Sqrt[stats["ACE"]["Variance"]]},
       {"Асимметрия ACE", stats["ACE"]["Skewness"]},
       {"Эксцесс ACE", stats["ACE"]["Kurtosis"]},
       {"Корреляция ACE–HD", stats["Correlation"]}}, outdir];
    (* 3.2: протокол LT-01…LT-08 *)
    t2 = m8table["3.2_lt_protocol", {"Тест", "Результат", "Свидетельство"},
      Table[With[{rec = lt[k]},
        {rec["ID"] <> " " <> m8ltDesc[rec["ID"]],
         If[rec["Pass"] === True, "Pass", "Fail"],
         m8witness[rec["Evidence"]]}], {k, Keys[lt]}], outdir];
    (* 3.3: метрики классификации; для K2 — макро-усреднение *)
    t3 = m8table["3.3_metrics_classification",
      {"Модель", "Accuracy", "AccuracyBaseline", "Precision", "Recall",
       "F1", "L"}, {
       {"K1", metrics["K1.Accuracy"], metrics["K1.AccuracyBaseline"],
        metrics["K1.Precision"], metrics["K1.Recall"],
        metrics["K1.F1Score"], ""},
       {"K2", metrics["K2.Accuracy"], metrics["K2.AccuracyBaseline"],
        metrics["K2.MacroPrecision"], metrics["K2.MacroRecall"],
        metrics["K2.MacroF1"], metrics["K2.L"]},
       {"Majority", metrics["Majority.Accuracy"], "", "", "", "", ""}},
      outdir];
    (* 3.4: регрессии и базы; n — объем выборки метрики *)
    t4 = m8table["3.4_metrics_regression", {"Модель", "RMSE", "MAE", "n"}, {
       {"Predict", metrics["Predict.RMSE"], metrics["Predict.MAE"], metrics["N.Test"]},
       {"ANN", metrics["ANN.RMSE"], metrics["ANN.MAE"], metrics["N.Test"]},
       {"ARMA", metrics["ARMA.RMSE"], metrics["ARMA.MAE"], 12},
       {"SeasonalNaive", metrics["SeasonalNaive.RMSE"],
        metrics["SeasonalNaive.MAE"], metrics["N.Test"]},
       {"Climatology", metrics["Climatology.RMSE"],
        metrics["Climatology.MAE"], metrics["N.Test"]},
       {"SeasonalNaive12", metrics["SeasonalNaive12.RMSE"],
        metrics["SeasonalNaive12.MAE"], 12},
       {"Climatology12", metrics["Climatology12.RMSE"],
        metrics["Climatology12.MAE"], 12}}, outdir];
    (* 3.5: кривые кластеризации по k; размеры кластеров при ElbowK —
       отдельным блоком: в MD после пустой строки вторая таблица, в
       CSV после пустой строки вторая шапка *)
    penRows = Table[{k, cl["Penalty"][k]["Mean"], cl["Penalty"][k]["SD"],
       Lookup[cl["Spread"], k, ""]}, {k, Keys[cl["Penalty"]]}];
    sizeRows = Table[{ToString[c], Counts[kLabels][c]}, {c, clusterIDs}];
    md = FileNameJoin[{outdir, "3.5_clusters.md"}];
    st = OpenWrite[md, CharacterEncoding -> "UTF-8"];
    WriteString[st, StringRiffle[Join[
       m8pipe[{"k", "Средний штраф", "SD штрафа", "Жаккар разбиений"}, penRows],
       {""},
       m8pipe[{"Кластер (k = " <> ToString[elbowK] <> ")", "Число лет"},
        sizeRows]], "\n"] <> "\n"];
    Close[st];
    csv35 = FileNameJoin[{outdir, "3.5_clusters.csv"}];
    st = OpenWrite[csv35, CharacterEncoding -> "UTF-8"];
    WriteString[st, StringRiffle[Join[
       {StringRiffle[m8csv /@ {"k", "Средний штраф", "SD штрафа",
           "Жаккар разбиений"}, ","]},
       StringRiffle[m8csv /@ #, ","] & /@ penRows,
       {""},
       {StringRiffle[m8csv /@ {"Кластер (k = " <> ToString[elbowK] <> ")",
           "Число лет"}, ","]},
       StringRiffle[m8csv /@ #, ","] & /@ sizeRows], "\n"] <> "\n"];
    Close[st];
    t5 = {md, csv35};
    (* 3.6: метрики по окнам (1971–1988, 1989–2005, 2006–2022), затем
       агрегаты Mean и SD *)
    t6 = m8table["3.6_wf_metrics",
      {"Окно", "Predict RMSE", "ANN RMSE", "ARMA RMSE",
       "SeasonalNaive RMSE", "Climatology RMSE", "K1 Accuracy",
       "K2 Accuracy"},
      Join[
       Table[With[{w = wf["Windows"][i]},
         m8wfRow[ToString[i] <> " (" <> ToString[w["TrainEnd"] + 1] <>
           "–" <> ToString[w["TestEnd"]] <> ")", w["Metrics"]]], {i, 3}],
       {m8wfRow["Mean", wf["Mean"]], m8wfRow["SD", wf["SD"]]}], outdir];
    (* 3.9: воспроизводимость из wl/out/repro.json (запуск из корня
       проекта); RawJSON обязателен: Import "JSON" в WL 15.0.1 дает
       список правил, и r["Runs"] остался бы невычисленным (факт
       поломки таблицы 3.9); без файла — второй прогон
       не выполнялся *)
    reproPath = FileNameJoin[{Directory[], "wl", "out", "repro.json"}];
    t7 = m8table["3.9_reproducibility", {"Показатель", "Значение"},
      If[FileExistsQ[reproPath],
       With[{r = Import[reproPath, "RawJSON"]},
        {{"Прогонов", r["Runs"]},
         {"Метрики идентичны", r["Identical"]},
         {"Максимальное расхождение", r["MaxAbsDiff"]}}],
       {{"Второй прогон", "второй прогон не выполнялся"}}], outdir];
    Join[t1, t2, t3, t4, t5, t6, t7]];

(* --- интерактивный notebook --- *)

ReportNotebook[state_Association, path_String] :=
   Module[{raw, testIdx, testRows, tp, pred, testYearsList,
      aceByYear, predByYear, cl, yearsMat, profilesByK, data,
      cell1, cell2, nb},
    raw = state["Raw"];
    testIdx = state["Split"]["Test"];
    testRows = raw[[testIdx]];
    tp = m8testPred[state];
    pred = tp["Pred"];
    testYearsList = testRows[[All, 1, 1]];
    (* месячные ACE по годам: GroupBy по году из Raw (данные непрерывны,
       по 12 месяцев на год) *)
    aceByYear = Map[#[[All, 2]] &, GroupBy[raw, #[[1, 1]] &]];
    predByYear = Association@
      Table[y -> Pick[pred, testYearsList, y], {y, Union[testYearsList]}];
    (* средние профили кластеров для каждого k из кривой кластеризации *)
    cl = state["Models"]["Cluster"];
    yearsMat = Partition[raw[[All, 2]], 12];
    profilesByK = Association@Table[
       With[{lab = cl["Clusters"][k]},
        k -> Association@
          Table[c -> Mean[Pick[yearsMat, lab, c]], {c, Union[lab]}]],
       {k, Keys[cl["Clusters"]]}];
    data = <|"Years" -> Keys[aceByYear], "Ace" -> aceByYear,
      "Predict" -> predByYear, "Profiles" -> profilesByK,
      "ElbowK" -> cl["ElbowK"]|>;
    (* код ячеек Manipulate — строки с экранированными кавычками; в
       ветке "наблюдение + прогноз" месяцы - наборы: Transpose[{a, pr}], иначе
       ChartLabels -> {months, None} ставит месяцы на ряды; профилям - PlotRange -> All (иначе автоматический диапазон отбрасывает вершины) *)
    cell1 = "Manipulate[
 Module[{months = {\"Янв\", \"Фев\", \"Мар\", \"Апр\", \"Май\", \"Июн\", \"Июл\", \"Авг\", \"Сен\", \"Окт\", \"Ноя\", \"Дек\"}, a, pr},
  a = atlData[\"Ace\"][year];
  pr = Lookup[atlData[\"Predict\"], year, Missing[\"NotAvailable\"]];
  If[MissingQ[pr],
   BarChart[a, ChartLabels -> months,
    PlotLabel -> \"Месячные значения ACE, \" <> ToString[year],
    AxesLabel -> {\"Месяц\", \"ACE\"}],
   BarChart[Transpose[{a, pr}], ChartLabels -> {months, None},
    ChartLegends -> {\"Наблюдение\", \"Регрессия (МНК)\"},
    PlotLabel -> \"Месячные ACE и прогноз, \" <> ToString[year],
    AxesLabel -> {\"Месяц\", \"ACE\"}]]],
 {{year, Last[atlData[\"Years\"]], \"Год\"},
  First[atlData[\"Years\"]], Last[atlData[\"Years\"]], 1}]";
    cell2 = "Manipulate[
 ListLinePlot[Values[atlData[\"Profiles\"][k]],
  DataRange -> {1, 12}, PlotMarkers -> Automatic, PlotRange -> All,
  PlotLegends ->
   LineLegend[\"Кластер \" <> ToString[#] & /@ Keys[atlData[\"Profiles\"][k]]],
  PlotLabel -> \"Средние профили кластеров, k = \" <> ToString[k],
  AxesLabel -> {\"Месяц\", \"ACE\"}],
 {{k, atlData[\"ElbowK\"], \"Число кластеров\"}, 2, 8, 1}]";
    (* System`Notebook обязательно квалифицированно: контекст пакета
       стоит раньше System` в $ContextPath, и голое Notebook здесь
       разрешалось бы в Atl`M8`Notebook — рекурсивный вызов вместо
       тетради (факт прогона 04.12.2026) *)
    nb = System`Notebook[{
      Cell["Циклоническая активность Северной Атлантики: интерактивный отчет", "Title"],
      Cell["Интерактивный отчет по анализу циклонической активности Северной Атлантики (1851–2022). Данные встроены в ячейку atlData, поэтому после выполнения ячеек (Evaluation → Evaluate Notebook) notebook работает автономно, без загрузки пакетов и файлов. Первый ползунок выбирает год и показывает месячные значения ACE и, для тестовых лет, прогноз регрессии МНК; второй выбирает число кластеров и показывает средние месячные профили кластеров.", "Text"],
      Cell["atlData = " <> ToString[data, InputForm] <> ";", "Input"],
      Cell[cell1, "Input"],
      Cell[cell2, "Input"]}];
    (* Export NB в headless-ядре печатает FrontEndObject::notavail
       из ToBoxes при сериализации тетради (файл валиден — проверено
       чтением и тестом M8-03); глушится только это сообщение *)
    Quiet[Export[path, nb, "NB"], FrontEndObject::notavail];
    path];

(* --- производительность и остатки --- *)

(* ResidualsPlot: состояние после M7; остатки считаются по test-строкам
   через m8testPred: ace строк Features минус прогноз Models["Predict"];
   гистограмма — m8resHist *)
ResidualsPlot[state_Association, outdir_] :=
   Module[{tp, res},
    tp = m8testPred[state];
    res = (Lookup[#, "ace"] & /@ tp["Rows"]) - tp["Pred"];
    m8plot["3.8_residuals_hist", m8resHist[N[res]], outdir]];

PerfPlot[perf_Association, outdir_] :=
   Quiet[Module[{pts, g},
     pts = Table[
       Thread[{N[perf["Sizes"]],
         N[Lookup[perf["Time"][op], perf["Sizes"]]]}],
       {op, Keys[m8perfNames]}];
     (* короткий заголовок — шесть оценок
        O(n^α) не влезали в ширину рисунка и обрезались слева; оценки
        остаются в таблице 3.7_perf; явный ImagePadding — подпись оси y
        наезжала на заголовок *)
     g = ListLogLogPlot[pts, Joined -> True, PlotMarkers -> Automatic,
       PlotLegends -> Placed[LineLegend[Values[m8perfNames]], Below],
       PlotLabel -> "Время работы операций от объёма данных (лог-лог шкала)",
       AxesLabel -> {"n", "Время, с"},
       PlotRange -> All,
       ImagePadding -> {{35, 15}, {10, 20}}];
     m8plot["3.7_perf_time_vs_n", g, outdir]],
    FrontEndObject::notavail];

(* таблица 3.7 собирается вручную (как 3.5_clusters), а не через
   m8table: MD- и CSV-ячейки времени разные. Время — в
   миллисекундах, в MD фиксированной формой NumberForm {8, 3} (сырые
   секунды печатались научной нотацией «1.33333 10^-7» с разрывом
   строки); {8, 3} безопасно: целая часть времени в мс заведомо короче
   8 цифр, поэтому NumberForm::reqsigz невозможен. α в MD — Round до
   0.001 с 4 значащими цифрами (без reqsigz), в CSV — машинное
   вещественное без обертки *)
PerfTable[perf_Association, outdir_] :=
   Module[{ops, header, mdRows, csvRows, md, csv, st},
    ops = Keys[m8perfNames];
    header = {"Операция", "n", "Время, мс", "Показатель степени α"};
    mdRows = Flatten[Table[
       {m8perfNames[op], ToString[n],
        ToString[NumberForm[N[1000 Lookup[perf["Time"][op], n]], {8, 3}]],
        ToString[N[Round[perf["Slope"][op], 0.001], 4]]},
       {op, ops}, {n, perf["Sizes"]}], 1];
    csvRows = Flatten[Table[
       {m8perfNames[op], n, N[1000 Lookup[perf["Time"][op], n]],
        N[perf["Slope"][op]]}, {op, ops}, {n, perf["Sizes"]}], 1];
    md = FileNameJoin[{outdir, "3.7_perf.md"}];
    st = OpenWrite[md, CharacterEncoding -> "UTF-8"];
    WriteString[st, StringRiffle[m8pipe[header, mdRows], "\n"] <> "\n"];
    Close[st];
    csv = FileNameJoin[{outdir, "3.7_perf.csv"}];
    (* CSV — через Export[..., "CSV"] с квотированием, как
       в m8table: заголовок содержит запятую («Время, мс»), и
       StringRiffle-вариант давал 5 полей в заголовке против 4 в
       строках *)
    Export[csv, Map[m8csv, Prepend[csvRows, header], {2}], "CSV",
     CharacterEncoding -> "UTF-8"];
    {md, csv}];

(* чистая функция операции по ее имени и подготовленным входам префикса
   n: тело замера PerfMeasure (help: коммутатор вместо шести копий
   цикла; $Failed & — недостижимая ветка полного перечисления) *)
m8perfCall[op_String, inp_Association] := Which[
   op == "load", Atl`M2`Load[inp["csv"]] &,
   op == "aggregate", Atl`M3`Preprocess[inp["pre"]] &,
   op == "features", (Atl`M4`Normalize[Atl`M4`Features[
       Atl`M4`Split[inp["pre"], inp["boundary"]]]] &),
   op == "kmeans", (FindClusters[inp["mat"], 4, Method -> "KMeans",
      DistanceFunction -> SquaredEuclideanDistance,
      RandomSeeding -> Atl`M1`Seed] &),
   op == "classify", Atl`M6`ClassifyK1[inp["feat"]] &,
   op == "predict", Atl`M6`RegressionPredict[inp["feat"]] &,
   True, $Failed &];

PerfMeasure::slope =
   "Наклон операции `1` не числовой; хронометраж недействителен.";

PerfMeasure::opfailed =
   "Операция `1` вернула $Failed или Failure при пробном вызове; хронометраж недействителен.";

(* PerfMeasure: логика хронометража переехала
   сюда из скрипта Perf.wl, чтобы тестировать ее пробником. Прежний
   скрипт присваивал perfTime[op][inp["n"]] по
   Module-переменной, а поиск шел по целым из sizes — ключи
   рассинхронизировались (Missing["KeyAbsent"]), LinearModelFit
   получал Missing (::desmat), perf.json оставался пустым. Здесь ключи
   Time — целые из sizes по построению Association@Table, без
   присваиваний assoc[k] = ... по цепочке Part *)
PerfMeasure[sizes_List, repeats_Integer] :=
   Module[{full, inputs, perfTime, perfSlope, bad},
    full = Atl`M3`Preprocess[
      Atl`M2`Load[FileNameJoin[{Directory[], "atlantic_ace.csv"}]]];
    inputs = Association@Table[
       With[{n = n},
        Module[{pre, boundary, feat, mat, tmp, rows},
         pre = <|"Raw" -> full["Raw"][[1 ;; n]]|>;
         boundary = pre["Raw"][[Floor[0.7 n], 1, 1]];
         feat = Atl`M4`Normalize[
           Atl`M4`Features[Atl`M4`Split[pre, boundary]]];
         mat = N[Partition[pre["Raw"][[All, 2]], 12]];
         tmp = FileNameJoin[{$TemporaryDirectory,
            "atl_perf_" <> ToString[$ProcessID] <> "_" <> ToString[n] <>
             ".csv"}];
         rows = Prepend[
           ({ToString[#[[1, 1]]] <> "-" <> m8pad2[#[[1, 2]]] <> "-" <>
               m8pad2[#[[1, 3]]], N[#[[2]]], N[#[[3]]]} & /@ pre["Raw"]),
           {"Timestamp", "Atlantic ACE", "Atlantic Hurricane Days"}];
         Export[tmp, rows, "CSV", CharacterEncoding -> "UTF-8"];
         <|n -> <|"pre" -> pre, "boundary" -> boundary,
            "feat" -> feat, "mat" -> mat, "csv" -> tmp|>|>]],
       {n, sizes}];
    (* пробный вызов каждой операции на наименьшем n вне замера (раньше
   аварийный выход из вложенного блока не прерывал функцию: подметание CSV
   шло уже после удаления файлов, замер продолжался на них же и
   функция возвращала обычный результат с кодом 0). Теперь
   плохие операции собираются выборкой, затем единая ветка:
   сообщения, подметание временных CSV и аварийный выход из
   внешнего блока — зеркально проверке наклонов *)
    bad = Select[Keys[m8perfNames], Function[op,
       Module[{r = m8perfCall[op, inputs[Min[sizes]]][]},
        r === $Failed || MatchQ[r, _Failure]]]];
    If[bad =!= {},
      Do[Message[Atl`M8`PerfMeasure::opfailed, k], {k, bad}];
      Do[If[FileExistsQ[inputs[k]["csv"]],
        DeleteFile[inputs[k]["csv"]]], {k, sizes}];
      Return[$Failed, Module]];
    perfTime = Association@Table[
       op -> Association@Table[
         With[{f = m8perfCall[op, inputs[n]]},
          (* AbsoluteTiming[f[]] - вызов операции; раньше
             стояло AbsoluteTiming[f] - измерялось «вычисление имени»
             чистой функции, то есть наносекунды шума таймера, а сама
             операция не выполнялась вовсе (все 24 времени perf.json
             3e-8..1.7e-6 с, наклоны бессмысленны) *)
          n -> Mean[Table[
             (SeedRandom[Atl`M1`Seed]; AbsoluteTiming[f[]][[1]]),
             {repeats}]]],
        {n, sizes}],
       {op, Keys[m8perfNames]}];
    perfSlope = Association@Table[
       op -> LinearModelFit[
          Thread[Log[N[sizes]] -> Log[N[Values[perfTime[op]]]]],
          x, x]["BestFitParameters"][[2]],
       {op, Keys[m8perfNames]}];
    Do[If[FileExistsQ[inputs[k]["csv"]],
      DeleteFile[inputs[k]["csv"]]], {k, sizes}];
    bad = Select[Keys[m8perfNames], ! NumericQ[perfSlope[#]] &];
    If[bad =!= {},
     Do[Message[Atl`M8`PerfMeasure::slope, k], {k, bad}];
     Return[$Failed, Module]];
    <|"Sizes" -> sizes, "Repeats" -> repeats, "Time" -> perfTime,
      "Slope" -> perfSlope|>];

(* --- ассоциативные правила и бикластеры (описательная ветвь C-3) --- *)

(* сообщения-гарды: в состоянии нет нужного ключа — например, таблицу
   запросили для состояния без ветви C-3 *)
Atl`M8`AssociationTable::nokey =
  "В состоянии нет ключа `1`; ожидается ключ Association с результатом AssociationStudy модуля M9.";
Atl`M8`BiclusterTable::nokey =
  "В состоянии нет ключа `1`; ожидается ключ Biclusters с параметрами и списком бикластеров модуля M10.";
Atl`M8`BiclusterPlot::nokey =
  "В состоянии нет ключа `1`; ожидается ключ Biclusters с главным бикластером и ключ Raw с исходными строками.";

(* пара файлов Markdown + CSV с разными ячейками: Markdown собирается из
   mdRows функцией m8pipe (через m8cell), CSV экспортируется из csvRows
   с машинными числами (m8csv) — как таблица 3.7_perf; m8table здесь не
   годится, он пишет обе формы из одних и тех же строк *)
m8tablePair[name_, header_, mdRows_, csvRows_, outdir_] :=
  Module[{md = FileNameJoin[{outdir, name <> ".md"}],
     csv = FileNameJoin[{outdir, name <> ".csv"}], st},
   st = OpenWrite[md, CharacterEncoding -> "UTF-8"];
   WriteString[st, StringRiffle[m8pipe[header, mdRows], "\n"] <> "\n"];
   Close[st];
   Export[csv, Map[m8csv, Prepend[csvRows, header], {2}], "CSV",
    CharacterEncoding -> "UTF-8"];
   {md, csv}];

(* таблица ассоциативных правил: все правила из state["Association"] в
   порядке модуля M9 (по убыванию Lift); антецедент и консеквент — списки
   имен элементов, в ячейку идут через запятую; Support, Confidence и Lift
   (точные рациональные) в Markdown печатаются фиксированной формой с
   четырьмя знаками после точки, в CSV — машинными вещественными, номер
   правила остается целым *)
AssociationTable[state_Association, outdir_] :=
  Module[{rules, header, mdRows, csvRows},
   If[! KeyExistsQ[state, "Association"],
    Message[Atl`M8`AssociationTable::nokey, "Association"];
    Return[$Failed, Module]];
   rules = state["Association"]["Rules"];
   header = {"№", "Антецедент", "Консеквент", "Support", "Confidence", "Lift"};
   mdRows = Table[With[{r = rules[[i]]},
      {i, StringRiffle[r["Antecedent"], ", "], StringRiffle[r["Consequent"], ", "],
       ToString[NumberForm[N[r["Support"]], {6, 4}]],
       ToString[NumberForm[N[r["Confidence"]], {6, 4}]],
       ToString[NumberForm[N[r["Lift"]], {6, 4}]]}], {i, Length[rules]}];
   csvRows = Table[With[{r = rules[[i]]},
      {i, StringRiffle[r["Antecedent"], ", "], StringRiffle[r["Consequent"], ", "],
       N[r["Support"]], N[r["Confidence"]], N[r["Lift"]]}], {i, Length[rules]}];
   m8tablePair["association_rules", header, mdRows, csvRows, outdir]];

(* таблица бикластеров: по строке на элемент state["Biclusters"]["Biclusters"]
   в порядке модуля M10; «Лет» — только число годов (полные списки годов
   остаются в biclusters.json: 105 годов в ячейку не помещаются), месяцы —
   через запятую; MSR в Markdown печатается фиксированной формой с тремя
   знаками после точки, в CSV — машинным вещественным; «Вырожден» — флаг
   Degenerate, который m8cell в Markdown печатает по-русски («да»/«нет»),
   а в CSV уходит как True/False *)
BiclusterTable[state_Association, outdir_] :=
  Module[{bics, header, mdRows, csvRows},
   If[! KeyExistsQ[state, "Biclusters"],
    Message[Atl`M8`BiclusterTable::nokey, "Biclusters"];
    Return[$Failed, Module]];
   bics = state["Biclusters"]["Biclusters"];
   header = {"№", "Лет", "Месяцы", "MSR", "Объём", "Вырожден"};
   mdRows = Table[With[{b = bics[[i]]},
      {i, Length[b["Years"]], StringRiffle[b["Months"], ", "],
       ToString[NumberForm[N[b["MSR"]], {5, 3}]], b["Volume"],
       TrueQ[b["Degenerate"]]}], {i, Length[bics]}];
   csvRows = Table[With[{b = bics[[i]]},
      {i, Length[b["Years"]], StringRiffle[b["Months"], ", "],
       N[b["MSR"]], b["Volume"], TrueQ[b["Degenerate"]]}], {i, Length[bics]}];
   m8tablePair["biclusters", header, mdRows, csvRows, outdir]];

(* русская форма слова по числу (1 год, 2 года, 5 лет) — для заголовка
   рисунка, который строится из данных *)
m8plural[n_Integer, forms_List] := forms[[Which[
   11 <= Mod[n, 100] <= 14, 3,
   Mod[n, 10] == 1, 1,
   2 <= Mod[n, 10] <= 4, 2,
   True, 3]]];

(* рисунок главного бикластера — первого (самого крупного) элемента
   state["Biclusters"]["Biclusters"]. Years — номера годов (1851, …), а не
   номера строк матрицы, поэтому порядок лет берется из Raw тем же
   GatherBy, что в Atl`M10`YearMatrix (первый элемент даты первой строки
   группы), и годы переводятся в номера строк через AssociationThread;
   подматрица год x месяц бикластера идет в MatrixPlot. Метки лет — с
   шагом около десяти (все 105 не помещаются), снизу — номера месяцев
   бикластера. Стохастики нет. Quiet — как в Figures:
   FrontEndObject::notavail печатается при построении графиков в
   headless-ядре, файл при этом валиден *)
BiclusterPlot[state_Association, outdir_] :=
  Quiet[Module[{bics, main, years, idx, rows, cols, sub, step, ticksY, ticksX, g},
    Which[
      ! KeyExistsQ[state, "Biclusters"],
       Message[Atl`M8`BiclusterPlot::nokey, "Biclusters"]; Return[$Failed, Module],
      ! KeyExistsQ[state, "Raw"],
       Message[Atl`M8`BiclusterPlot::nokey, "Raw"]; Return[$Failed, Module]];
    bics = state["Biclusters"]["Biclusters"];
    main = bics[[1]];
    years = GatherBy[state["Raw"], #[[1, 1]] &][[All, 1, 1, 1]];
    idx = AssociationThread[years -> Range[Length[years]]];
    rows = Lookup[idx, main["Years"]];
    cols = main["Months"];
    sub = Atl`M10`YearMatrix[state][[rows, cols]];
    step = Max[1, Quotient[Length[rows], 10]];
    ticksY = Table[{i, ToString[main["Years"][[i]]]}, {i, 1, Length[rows], step}];
    ticksX = Table[{j, ToString[cols[[j]]]}, {j, Length[cols]}];
    g = MatrixPlot[sub,
      PlotLabel -> "Главный бикластер: " <>
        ToString[Length[main["Years"]]] <> " " <>
        m8plural[Length[main["Years"]], {"год", "года", "лет"}] <> " × " <>
        ToString[Length[cols]] <> " " <>
        m8plural[Length[cols], {"месяц", "месяца", "месяцев"}] <>
        " (MSR = " <> ToString[NumberForm[N[main["MSR"]], {5, 3}]] <> ")",
      FrameLabel -> {"Год", "Месяц"},
      FrameTicks -> {{ticksY, None}, {ticksX, None}},
      ImagePadding -> All,
      ImageSize -> {420, 640}];
    m8plot["bicluster_main", g, outdir]],
   FrontEndObject::notavail];

End[];
EndPackage[];
