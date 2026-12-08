(* M1Environment.wl :: Atl`M1` — инициализация окружения и воспроизводимость.
   Init[] задаёт генератор случайных чисел проектной затравкой, устанавливает $TimeZone в 0 (UTC)
   и возвращает отчёт об окружении; EnvReport[] сообщает о текущем ядре. *)

BeginPackage["Atl`M1`"];

Atl`M1`Init::usage = "Atl`M1`Init[] инициализирует генератор случайных чисел затравкой Atl`M1`Seed, устанавливает $TimeZone равным 0 и возвращает ассоциацию окружения <|Version, Seed, TimeZone, HashReference|>.";
Atl`M1`EnvReport::usage = "Atl`M1`EnvReport[] возвращает ассоциацию окружения <|Version, Seed, TimeZone, HashReference|>: Version и TimeZone отражают текущее ядро, Seed и HashReference — константы проекта.";
Atl`M1`Seed::usage = "Atl`M1`Seed — общая для всего проекта затравка генератора случайных чисел (20261129); серии затравок строятся как Seed + k.";
Atl`M1`HashReference::usage = "Atl`M1`HashReference — эталонный хеш SHA-256 файла atlantic_ace.csv (шестнадцатеричная запись в нижнем регистре).";

Begin["`Private`"];

(* Сначала Unprotect, чтобы повторный Get в том же ядре перезагружал пакет
   без сообщений: Set на Protected-символе выдаёт Set::wrsym даже при одинаковом значении. *)
Unprotect[Atl`M1`Seed, Atl`M1`HashReference];

Atl`M1`Seed = 20261129;
Atl`M1`HashReference = "2b965c0058008260068e73607a7ee01c201e04c9a35ac82a47cf69857d1154b7";
Protect[Atl`M1`Seed, Atl`M1`HashReference];

EnvReport[] := <|
  "Version" -> $Version,
  "Seed" -> Atl`M1`Seed,
  "TimeZone" -> $TimeZone,
  "HashReference" -> Atl`M1`HashReference
|>;

Init[] := (
  SeedRandom[Atl`M1`Seed];
  $TimeZone = 0;
  EnvReport[]
);

End[];
EndPackage[];
