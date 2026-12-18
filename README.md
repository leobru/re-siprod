# re-siprod

Восстановление описания СИПРОД — системы подготовки документации для БЭСМ-6
(в основном на Фортране).  В СИПРОДе набраны описания ОС «Диспак» на сайте
[besm6.github.io](https://github.com/besm6/besm6.github.io/tree/master/wiki)
(файлы `*.txt`, начинающиеся с `*RED`).  Исходных текстов и документации
системы не сохранилось; входной язык восстановлен по объектному коду
библиотеки и опытам в эмуляторе.

Результат — **[SIPROD.md](SIPROD.md)**: справочник по режимам (`*RED`, `*NOT`,
`*SUB`, `*IPO`, `*HCH`), управляющим последовательностям и сообщениям об
ошибках.  Журнал опытов — [notes/commands.md](notes/commands.md).

## Состав

| путь | что это |
|---|---|
| `siprod.bin`, `siprod.list` | образ личной библиотеки СИПРОДа и её оглавление |
| `dtr/*.dtr`, `dtran-siprod.sh` | директивы детранслятора DTRAN для каждого модуля и сценарий его запуска |
| `tests/siprod/` | запуск СИПРОДа в эмуляторе, регрессионные примеры, проверка на документах вики |
| `tools/` | трассировка ветвей диспетчера, покрытие кода, разбор команд в документах |
| `fortran/` | восстановленный `*FORTRAN`-исходник (83/83), прошедший round-trip через DTRAN (см. `notes/fortran-roundtrip.md`) |
| `madlen/` | аннотированный Madlen остальных 15 модулей (точный round-trip через `*MADLEN`+DTRAN) |
| `toc/` | подключение оглавления: изменённые `SCHEMA`/`TITLE`/`BEGTUR`/`BEGPUS`/`WRITUR`/`ENDTUR` и новый `TURADD` (карта `*TUR [заголовок]`) |

## Использование

Нужны эмуляторы [dispak](https://github.com/leobru/dispak) (опция `--coverage`
используется инструментами в `tools/`) и [dubna](https://github.com/besm6/dubna)
в `PATH`.

```
make            # детранслированные листинги build/*.dtran и карты загрузки
make test       # регрессия, вики (WIKI=каталог), харнес TURINYS
make toc        # незадействованное оглавление BEGTUR/WRITUR/ENDTUR/BEGPUS
make coverage   # код, не пройденный ни одним примером
```

Отформатировать свой текст:

```
tests/siprod/run.sh файл              # всё после *EXECUTE: *RED ... *E / *END
tests/siprod/run.sh -T файл           # то же с оглавлением (*TUR [заголовок] перед *RED)
tests/siprod/frag.sh 'строка' ...     # быстрый опыт с несколькими строками *RED
tests/siprod/toc_run.sh basic|wide|err101   # TURINYS вне SCHEMA
```

Язык директив DTRAN:
[Dtran-instr.md](https://github.com/besm6/besm6.github.io/blob/master/wiki/Dtran-instr.md).

## Лицензия

MIT, см. [LICENSE.txt](LICENSE.txt).
