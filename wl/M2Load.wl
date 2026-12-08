(* M2Load.wl :: Atl`M2` — загрузка данных и структурный контроль качества (раздел 3, модуль M2).
   Пакет предполагает предварительную загрузку Atl`M1` (wl/M1Environment.wl); M1 отсутствует в $Path,
   поэтому здесь он не запрашивается — Atl`M1`Init и Atl`M1`HashReference используются с полной
   квалификацией. Load[] импортирует CSV-файл и возвращает строки {{y, m, d}, ace, hd} с вещественными
   числами машинной точности. StructuralQC[] сообщает число строк/столбцов, пропущенные ячейки,
   дубликаты дат, совпадение хеша и охват дат. *)

BeginPackage["Atl`M2`"];

Atl`M2`Load::usage = "Atl`M2`Load[path] вызывает Atl`M1`Init[], импортирует CSV по пути path и возвращает <|Raw, SourcePath, Hash|>, где Raw — список {{y, m, d}, ace, hd} с целыми тройками дат и вещественными ace, hd машинной точности (нули — наблюдения, а не пропуски), Hash — SHA-256 в нижнем регистре. Заголовок {Timestamp, Atlantic ACE, Atlantic Hurricane Days} и ровно три поля в строке не проверяются: нет файла — штатное сообщение Import, чужой или повреждённый файл виден по HashMatch -> False в StructuralQC.";
Atl`M2`StructuralQC::usage = "Atl`M2`StructuralQC[state] возвращает <|Rows, Cols, Missing, Duplicates, Hash, HashMatch, DateRange|>. Missing подсчитывает нечисловые ячейки ACE/HD (нули — наблюдаемые значения, а не пропуски), Duplicates равно Rows минус число различных дат, Hash берётся из state (None, если отсутствует), HashMatch сравнивает Hash с Atl`M1`HashReference, DateRange — это {minDate, maxDate}. Пустой Raw даёт штатные сообщения Part.";

Begin["`Private`"];

(* Import сам разбирает числа (Integer или Real в зависимости от пути к файлу); строки остаются строками *)
toNum[x_] := If[NumericQ[x], N[x], x];

parseRow[{ts_, ace_, hd_}] := {
  DateValue[ts, {"Year", "Month", "Day"}],
  toNum[ace],
  toNum[hd]
};

Load[path_String] := Module[{rows},
  Atl`M1`Init[];
  rows = Rest[Import[path, "CSV"]];
  <|
    "Raw" -> parseRow /@ rows,
    "SourcePath" -> path,
    "Hash" -> FileHash[path, "SHA256", "HexString"]
  |>
];

StructuralQC[state_Association] := Module[{raw = Lookup[state, "Raw", {}], hash = Lookup[state, "Hash", None], dates},
  dates = raw[[All, 1]];
  <|
    "Rows" -> Length[raw],
    "Cols" -> Length[raw[[1]]],
    "Missing" -> Count[Flatten[raw[[All, {2, 3}]]], x_ /; ! NumericQ[x]],
    "Duplicates" -> Length[dates] - Length[DeleteDuplicates[dates]],
    "Hash" -> hash,
    "HashMatch" -> hash === Atl`M1`HashReference,
    "DateRange" -> Sort[dates][[{1, -1}]]
  |>
];

End[];
EndPackage[];
