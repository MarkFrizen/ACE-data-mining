(* M3Preprocess.wl :: Atl`M3` — предобработка, семантический контроль качества и описательная статистика.
   Раздел 3, модуль M3. Принимает состояние Atl`M2`Load и возвращает его с ключами TSAce, TSHD (ряды
   EventSeries для ACE и HD на календарной шкале), Annual (годовые суммы ACE) и Stats (описательная
   статистика). Нули — наблюдаемое отсутствие активности, не пропуски: ничего не отбрасывается и не
   интерполируется. Годовые суммы — окна по календарным годам TimeSeriesAggregate, привязанные к первому
   моменту времени, поэтому ряд должен начинаться 1 января. Статистики — описательные, по полной выборке.
   Особенность WL 15.0.1: значения ряда берите через Normal[ts["Values"]] или ts["Path"]; ts["Times"] — числа AbsoluteTime. *)

BeginPackage["Atl`M3`"];

Atl`M3`Preprocess::usage = "Atl`M3`Preprocess[state] принимает состояние от Atl`M2`Load и возвращает его с ключами TSAce и TSHD (ряды EventSeries ACE и HD, нули сохраняются), Annual (годовые суммы ACE) и Stats (описательная статистика с месячным профилем). Не-ассоциация остаётся невычисленной; формат Raw не проверяется: некорректный Raw не гарантирует $Failed, возможны штатные сообщения WL (Part, Median::rectn, Quartiles::rectn). Ряд ACE, не начинающийся 1 января, даёт $Failed с сообщением Atl`M3`AnnualAggregate::start.";
Atl`M3`AnnualAggregate::usage = "Atl`M3`AnnualAggregate[ts, method] агрегирует значения ряда EventSeries ts в окна по календарным годам средствами TimeSeriesAggregate (приращение даты \"Year\", метки времени в начале окна) и возвращает EventSeries. Окна привязаны к первому моменту времени, поэтому ts должен начинаться 1 января; иначе возвращается $Failed с сообщением Atl`M3`AnnualAggregate::start. Прочие входы остаются невычисленными. Метод по умолчанию — Total (в отличие от самого TimeSeriesAggregate, где по умолчанию Mean).";

Begin["`Private`"];

Atl`M3`AnnualAggregate::start = "Для агрегации по календарным годам ряд должен начинаться 1 января; первая метка времени — `1`.";

(* Quiet подавляет штатное DateObject::str, которое WL 15.0.1 ложно выдаёт от TimeSeriesAggregate при построении меток окон *)
AnnualAggregate[ts_EventSeries, method_:Total] := Module[{t0 = First[ts["Times"]]},
  If[DateValue[t0, {"Month", "Day"}] =!= {1, 1},
    Message[Atl`M3`AnnualAggregate::start, DateObject[t0]]; Return[$Failed, Module]];
  Quiet[TimeSeriesAggregate[ts, {{"Year"}, Left}, method], DateObject::str]];

(* Описательная статистика одного показателя; эксцесс приводится по соглашению Wolfram Language
   (Pearson, нормальное распределение = 3) вместе с избыточной формой. *)
describe[vals_List] := <|
  "Mean" -> Mean[vals],
  "Variance" -> Variance[vals],
  "Median" -> Median[vals],
  "Quartiles" -> Quartiles[vals],
  "Skewness" -> Skewness[vals],
  "Kurtosis" -> Kurtosis[vals],
  "ExcessKurtosis" -> Kurtosis[vals] - 3,
  "Zeros" -> Count[vals, x_ /; x == 0],
  "NonZero" -> Count[vals, x_ /; x > 0]
|>;

(* Месячный профиль одного показателя: среднее значение и число ненулевых значений *)
monthProfile[vals_List] := <|"Mean" -> Mean[vals], "NonZero" -> Count[vals, x_ /; x > 0]|>;

Preprocess[state_Association] := Module[{raw = state["Raw"], dates, months, ace, hd, tsAce, tsHd, ann},
  dates = raw[[All, 1]];
  months = dates[[All, 2]];
  ace = raw[[All, 2]];
  hd = raw[[All, 3]];
  tsAce = EventSeries[Thread[{dates, ace}]];
  tsHd = EventSeries[Thread[{dates, hd}]];
  ann = AnnualAggregate[tsAce];
  If[Head[ann] =!= EventSeries, Return[$Failed, Module]];
  Join[
    state,
    <|
      "TSAce" -> tsAce,
      "TSHD" -> tsHd,
      "Annual" -> AssociationThread[DateValue[#, "Year"] & /@ ann["Times"], Normal[ann["Values"]]],
      "Stats" -> <|
        "ACE" -> describe[ace],
        "HD" -> describe[hd],
        "Correlation" -> Correlation[ace, hd],
        "Monthly" -> Association@Table[
          m -> <|"ACE" -> monthProfile[Pick[ace, months, m]], "HD" -> monthProfile[Pick[hd, months, m]]|>,
          {m, 1, 12}]
      |>
    |>
  ]
];

End[];
EndPackage[];
