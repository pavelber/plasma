# NOMAD (CODA2): исходники и сборка

NOMAD — столкновительно-радиационный код (collisional-radiative code)
Ю. В. Ральченко (с 1993 г.) и Dipti (с 2016 г.). На сервере он лежит в
`/home1/fnbern/Yu11/CODA2`, исполняемый файл называется `coda`. Скрипты этого
репозитория (`run.py`, `create_all_from_databases.py` и др., см.
[docs/scripts.md](../docs/scripts.md)) готовят для него входные файлы
`IN1.INP`, `EXCIT.INP`, `SPECTR.INP`, `RREC.INP`, `BCFP.INP` и т.д.

## Откуда файлы

- Дерево сборки (Makefile, `Make.conf-*`, библиотеки в подпапках) взято из
  `G:\My Drive\plasma\coda-builds\CODAKr.zip` (папка `CODA2/`, ноябрь 2021).
  Без `*.o` и `a.out`.
- `codan.f` и `param.inc` — новее архивных, присланы отдельно (получены 2026-11-20).
  От `codan.f` из архива отличаются ~840 строками: правки вывода, обнуление
  отрицательных `SVFRR`/`SVFI3B`, другие имена файлов уровней автоионизационных
  состояний и т.п.
- В той же папке на Google Drive: `CODAFe.zip` (то же для Fe) и `C-win.zip` —
  сборка под Windows (март 2026) с готовым `coda.exe` и входными файлами для
  углерода.

## Структура

| Путь | Что это |
|---|---|
| `codan.f` | Основная программа `PROGRAM NOMAD` и почти все подпрограммы. |
| `param.inc` | Размерности, задаваемые при компиляции (см. ниже). `param.inc.*` — старые варианты. |
| `Makefile` | Собирает библиотеки в подпапках, потом `coda`. |
| `Make.conf` | Флаги компилятора, подключается из `Makefile`. По умолчанию — gfortran, Linux. |
| `Make.conf-*` | Варианты из оригинала: gfortran 7/8/9 (`-g` или `-O2`), Intel `ifort`, отладка. |
| `stop.c` | `mystop_()` — `raise(SIGSTOP)`. В `codan.f` вызов закомментирован. |
| `quadpack/` | QUADPACK: `DQAG`, `DQAGI` и др. → `libnomad.a` |
| `dgefs/` | `DGEFS` (SLATEC), `DVODE` (решатель ОДУ) → `libnomad.a` |
| `xerror/` | Урезанный LAPACK/BLAS (`DGESV` и зависимости) + `XERROR` → `xerror.a` |
| `ions/` | `HEXCS` (сечения ионами) → `libnomad.a` |
| `fnnl/` | `FNNL`, `FNLNL` (водородоподобные силы осцилляторов) → `libnomad.a` |
| `split/` | Старая (2018) версия `codan.f`, разбитая по подпрограммам. В сборке не участвует. |
| `qagi/` | Старый вариант QUADPACK и старый `CODAn.f`. В сборке не участвует. |

Внешние библиотеки не нужны: всё, включая LAPACK, собирается из этих папок.

## `param.inc`

Задаёт размерности массивов: `NIMIN`/`NIMAX` (диапазон ионов), `NNTRMS` (макс.
число обычных уровней на ион), `NATRMS` (автоионизационных), `NDIM` (общее число
состояний), `NPI` (макс. шагов в `PARAM.INP`) и др. Размерности должны
соответствовать входной базе. Если они не совпадают, программа сама пишет
«Recompile...». Тогда нужно поправить `param.inc` и пересобрать (`make clean`,
затем `make`).

## Сборка под Linux

Нужны `gfortran`, `gcc`, `make`. В Ubuntu (в том числе в WSL на Windows):

```sh
sudo apt install gfortran gcc make
```

Сборка:

```sh
cd nomad
make
```

Результат — `./coda`. Пересборка после правки `param.inc`:

```sh
make clean
make
```

Флаги из `Make.conf`:

```
FFLAGS = -O2 -fdefault-integer-8 -mcmodel=large -ffixed-line-length-132 -ffast-math -finline-functions -funroll-loops
```

- `-fdefault-integer-8` обязателен: код рассчитан на 8-байтные целые
  (у Intel — `-i8`). Без него ошибка «Return type mismatch of function 'nidx'».
- `-ffixed-line-length-132`: строки выходят за 72-ю колонку.
- `-mcmodel=large`: большие статические массивы при больших `param.inc`.

**Статическая сборка** (для запуска на другой Linux-машине):

```sh
make clean
make static
```

`make static` пересобирает всё с `-static` (сам делает `make clean`): в
бинарник входят `libgfortran`, `libquadmath` и glibc, и ему не нужны библиотеки
на целевой машине. При этом `-mcmodel=large` заменяется на `-mcmodel=medium`:
со статической glibc `large` не линкуется («relocation R_X86_64_PLTOFF64 against
STT_GNU_IFUNC symbol `memset' isn't supported»), а `medium` тоже допускает
статические массивы больше 2 ГБ. Проверено в WSL Ubuntu. Проверить можно командой `ldd coda`: она должна ответить
«not a dynamic executable». Обычный `make` даёт динамический бинарник: он
запустится на другой машине, только если там установлен `libgfortran` и glibc
не старше, чем в системе, где собирали.

## Сборка под Windows

Проверено с gfortran 16.1 (WinLibs, MinGW-w64 UCRT):

1. Заменить `stop.c` на вариант с `exit(1)` вместо `raise(SIGSTOP)` (в
   Windows нет `SIGSTOP`), как в `C-win.zip`.
2. Запустить `mingw32-make MAKE=mingw32-make` (иначе подпапки вызывают `make`,
   которого нет в PATH).

Получается `coda.exe`. `mingw32-make MAKE=mingw32-make static` даёт `coda.exe`
без зависимости от DLL компилятора. Пробный расчёт на нём не запускался.

## Запуск

Из директории с `*.INP` файлами: `./coda`. Результаты пишутся в `*.dat`
(`inform.dat`, `total.dat`, `groundpp.dat`, `param.dat`, ...) и `*.bin`.

Если в рабочей директории нет `MAZZ.INP` или `GUFAC.INP` (при `NDIREC = ±3/±4`),
код ищет их в `/opt/codes/NOMAD/inp/common/`.
