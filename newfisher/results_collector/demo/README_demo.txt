Пример для CollectResults.exe (2026-11-20)

Все расчёты: Kr, Co2feb26_Generic_v3.exe, входные файлы из Code2_Febr2026_Generic,
Stop time 65 пс (готов кадр 1 с центром 50 пс), каждый расчёт ~4.5 мин.

  Kr_base         Params2.inp как в Code2_Febr2026_Generic
  Kr_Te3000       то же, Te=Ti в BS и core 4200 -> 3000 эВ (t1-t4)
  Kr_TD20000      то же, TD в BS и core 9000 -> 20000 эВ (t1-t5)
  Kr_TD_example   строки ni, Te, TD взяты из присланного "Параметры.txt"
  Kr_u3D_example  строки Nbs, R1-R3, ni, Te, u3D из "Параметры2.txt" (старый формат с u3D).
                  Generic-версия читает эти строки как TD [эВ], поэтому настоящего
                  расчёта здесь нет: Frames.dat скопирован из Kr_base, только чтобы
                  показать, как программа разбирает формат u3D.
  Kr_not_started  только входные файлы (расчёт не запускался)
  заметки         не расчёт Code2

results\  - то, что создал CollectResults.exe (запущен в этой папке).

2026-11-27: settings.txt - пример настроек (энергии для таблиц 1 и 5, множитель 2,
четыре участка конволюции: gauss, lorentz, box, formula; энергия 13000.000 нарочно
отсутствует в LineInfo, чтобы показать "not found"). results\ пересчитан:
добавлены <расчёт>_tables.txt и <расчёт>_Spektrum.dat. В Kr_u3D_example нет файлов
LineInfo/emiAbso/EffSpIns (там только скопированный Frames.dat), поэтому таблицы пустые.
