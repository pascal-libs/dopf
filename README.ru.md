# dOPF

[![Make](https://github.com/pascal-libs/dopf/actions/workflows/make.yml/badge.svg)](https://github.com/pascal-libs/dopf/actions/workflows/make.yml)

[English](README.md) | Русский

## Общее описание
Лёгкая, интуитивная и быстрая объектная персистентность (OPF / ORM) для быстрой и простой разработки приложений с базами данных.
Библиотека задумана, чтобы упростить работу с базами данных: разработчик работает с данными на уровне объектов, и код становится чище и понятнее.
Free Pascal ORM (Lazarus ORM) над SQLite, PostgreSQL и MySQL/MariaDB — и над любой другой СУБД, которую умеет вести пакет `sqldb` FPC.

## Быстрый старт

Установите через Online Package Manager (Lazarus: *Packages → Online Package Manager*, поиск `dOPF`, *Install*) или склонируйте репозиторий и откройте `packages/dopfrt.lpk`. Затем полный круг — создали, вставили, прочитали сгенерированный ключ обратно:

```pascal
opf.Entity.Name := 'Waldir';
opf.Add; // the database generates the key, the entity receives it
WriteLn('New Id: ', opf.Entity.Id);
```

Эти строки взяты дословно из [простого примера](#simple-example) ниже — самой маленькой полной программы (соединение, класс сущности, явная транзакция, полный цикл CRUD) — которая компилируется слово в слово как `demos/opf/readme/demo1.lpr`. Папка `demos/` держит один проект на тему: обычный и сущностный OPF, сессии с отложенной записью, связи, типизированные критерии, SQL-билдеры, DDL и diff схемы.

## Основные характеристики
1. Объектно-реляционное отображение: dOPF позволяет работать с объектами, которые автоматически отображаются на таблицы базы данных, упрощая манипуляции с данными.
2. Поддержка разных СУБД: библиотека поддерживает многие системы управления базами данных, включая MySQL, PostgreSQL, SQLite (и любые другие, которые поддерживает пакет `sqldb` FPC),
что делает её универсальным инструментом разработки приложений.
3. Гибкость и расширяемость: dOPF даёт варианты настройки поведения ORM, позволяя подстроить его под свои нужды.
Множество классов, включая разнообразные дженерики.
4. Максимальная совместимость с нативными классами благодаря использованию TSQLQuery и соответствующих соединений с базой.

## IDE
Lazarus IDE / Free Pascal. Требуется FPC 3.2.2 или новее — версия, под которой разрабатывается и тестируется набор; CI собирает каждую демку и прогоняет тесты FPCUnit на apt-тулчейнах раннеров Ubuntu (ubuntu-latest — нога, через которую проходит релиз; более старый LTS-образ работает как экспериментальная, «дозволено падать» нога).

## Простой пример

### `TdGSQLdbEntityOpf`
Это дженерик-оператор ORM (объектно-реляционного отображения), упрощающий операции с базой.
Специализировав его на `TPerson`, вы получаете CRUD-операции над таблицей Person напрямую, без шаблонного SQL.
Флейвор ниже владеет объектом `Entity`, с которым работают вызовы; более низкоуровневый
`TdGSQLdbOpf` вместо этого передаёт сущность в каждый вызов (`Add(APerson)`, `Get(APerson)`,
...). Первый вариант демонстрирует `demos/opf/entity`, второй — `demos/opf/normal`.

### Apply:
Apply вытесняет накопленные обновления запроса (если они есть) и коммитит активную транзакцию.
Сами стейтменты выполняются сразу при вызове `Add`, `Modify`, `Remove` или `Execute` —
до `Apply` ничего не буферизуется. Начиная с dOPF 4.0 запись без активной транзакции
поднимает `EdQuery` (StrictTransactions — значение по умолчанию, см. Transactions);
в режиме совместимости `Apply` пишет предупреждение в лог и не делает ничего.

### Add, Modify и Remove:
Add: добавляет новую запись в базу.
Modify: обновляет существующую запись по ID сущности.
Remove: удаляет запись, определяемую ID сущности.

### Save:
Save вставляет или обновляет по ключу: незаданный ключ (`''` или `0` на первом
свойстве первичного ключа) — новая строка — вставка идёт как у `Add`, и сгенерированный
ключ попадает в сущность; любое другое значение обновляет строку, как `Modify`.
Составной ключ решается по первой компоненте; таблице без первичных ключей обновлять
нечего, поэтому она вставляет. Под отложенной сессией решение принимается в момент
вызова, и вставка/обновление ставится в очередь как своё (см. *Deferred writes*).
`SaveWithRelations` принимает то же решение для главной сущности перед связями.

### Сгенерированные первичные ключи
`Add` с параметрами по умолчанию не отправляет ключ сущности в базу. После INSERT
dOPF читает ключ, сгенерированный базой, обратно в первое свойство первичного ключа
сущности (`Table.PrimaryKeys[0]`, по умолчанию `id`). Раньше свойство ключа оставалось
0 после `Add`; теперь оно заполняется.

```pascal
opf.Entity.Name := 'Waldir';
opf.Add;
WriteLn('New Id: ', opf.Entity.Id);
```

Вызовите `Add(False)`, чтобы вставить явно выбранный ключ — тогда dOPF оставит
ключ сущности нетронутым. Автоматически заполняются только целочисленные ключи
(`Integer`/`Int64`); строковые ключи (UUID и подобные) остаются заботой вызывающего.
Если брокер не может сообщить ключ (неподдерживаемый драйвер или собственный брокер),
ничего не записывается — и сессия пока не может отслеживать строку, её ключ неизвестен:
первая загрузка создаёт экземпляр строки. То же верно для составного ключа: обратное
чтение покрывает только первую ключевую колонку, поэтому строка, вставленная без
своих ключевых колонок, тоже не отслеживается.

Поддержка драйверов (SQLdb-брокер, классификация по `ConnectorType`):

| База | Используемый стейтмент |
|---|---|
| SQLite | `select last_insert_rowid()` |
| MySQL / MariaDB | `select LAST_INSERT_ID()` |
| PostgreSQL | `select lastval()` — если INSERT не трогал последовательность, ключ просто не сообщается |
| остальные | не сообщается, ключ сущности остаётся нетронутым |

### Сущности:
Отдельные записи представлены экземплярами `TPerson`.
Несколько записей хранятся в коллекции (Topf.TEntities), по которой можно идти `for..in`.

```pascal
program demo1;

{$mode objfpc}{$H+}

uses
  dOpf, dSQLdbBroker, sqlite3conn, sysutils;

type
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  Topf = specialize TdGSQLdbEntityOpf<TPerson>;

var
  _con: TdSQLdbConnector = nil;

function con: TdSQLdbConnector;
begin
  if not Assigned(_con) then
  begin
    _con := TdSQLdbConnector.Create(nil);
    _con.Logger.Active := True;
    _con.Logger.FileName := 'OUTPUT.LOG';
    _con.Driver := 'sqlite3';
    _con.Database := '../../data.sqlite3';
  end;
  Result := _con;
end;

var
  i: TPerson;
  pers: Topf.TEntities;
  opf: Topf;
  waldirId, anonId: Int64;
begin
  opf := Topf.Create(con, 'person');
  pers := Topf.TEntities.Create;
  try
    con.StartTransaction;
    try
      WriteLn('Empty table');
      opf.Empty;
      WriteLn('Done.');

      WriteLn('Add Waldir');
      opf.Entity.Name := 'Waldir';
      opf.Add; // the database generates the key, the entity receives it
      waldirId := opf.Entity.Id;
      WriteLn('Done. Id = ', waldirId);

      WriteLn('Add Anonymous');
      opf.Entity.Name := 'Anonymous';
      opf.Add;
      anonId := opf.Entity.Id;
      WriteLn('Done. Id = ', anonId);

      WriteLn('Modify name of Waldir to Waldir Paim');
      opf.Entity.Id := waldirId;
      opf.Entity.Name := 'Waldir Paim';
      opf.Modify;
      WriteLn('Done.');

      WriteLn('Remove Anonymous');
      opf.Entity.Id := anonId;
      opf.Remove;
      WriteLn('Done.');

      opf.Apply; // commits the transaction
    except
      con.Rollback;
      raise;
    end;

    WriteLn('Get Waldir Paim');
    opf.Entity.Id := waldirId;
    if opf.Get then
      WriteLn(opf.Entity.Id, ', ', opf.Entity.Name)
    else
      WriteLn('Not found.');
    WriteLn('Done.');

    WriteLn('Search for names containing "a" (order by id DESC)');
    opf.Entity.Name := '%a%';
    opf.Search(pers, nil,
      'select * from person where name like (:name) order by id desc');
    for i in pers do
      WriteLn(i.Id, ', ', i.Name);
    pers.Clear;
    WriteLn('Done.');
  finally
    pers.Free;
    opf.Free;
  end;

  ReadLn;

  FreeAndNil(_con);

end.
```

Пример выше — это `demos/opf/readme/demo1.lpr`, хранимый компилируемым слово в слово. Остальные
демки репозитория прогоняют тот же API на SQLite: `demos/opf/entity` (шаги add/modify/remove/get
примера над большим числом строк, включая явные ключи через `Add(False)`, и критерий-API вместо
«сырого» `Search`), `demos/opf/normal` (флейвор с параметрами-аргументами вызова), `demos/opf/validate`
(переопределение `DoUpdating`, проверяющее сущность до записи), `demos/entity` (запросный уровень
`TdGSQLdbEntityQuery`), `demos/query` (критерий-API без SQL-строк), `demos/relations` (связи и
типизированные коллекции), `demos/session` (единица работы сессии, коммит и откат) и
`demos/sqlbuilder` (стейтменты, которые генерируют билдеры).

## Связи

Класс сущности, наследующий `TdRelationalEntity` (юнит `dOpfRelations`), объявляет свои
связи один раз в переопределённом `ConfigureRelations`; объявление при первом обращении
становится общими метаданными класса, и каждый экземпляр класса переиспользует их.
Существует четыре вида связей, каждый со своими сторонами параметров:

```pascal
type
  TPerson = class(TdRelationalEntity)
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  end;

  TOrder = class(TdRelationalEntity)
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  end;

  TProfile = class(TdRelationalEntity)
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  end;

  TTag = class(TdRelationalEntity)
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  end;

procedure TPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // HasOne/HasMany: the foreign key names the column of the TARGET table
  // that holds the owner key (orders.person_id), the local key names the
  // key property of THIS entity (id)
  HasMany('Orders', TOrder, 'orders', 'person_id', 'id');
  HasOne('Profile', TProfile, 'profiles', 'person_id', 'id');

  // BelongsToMany joins a mapping table; its columns are named by the
  // declaration: AForeignKey is the column the target joins on
  // (person_tags.tag_id), ALocalColumn the one carrying the owner key
  // (person_tags.person_id), ALocalKey the key property of THIS entity
  // whose value binds to ALocalColumn
  BelongsToMany('Tags', TTag, 'tags', 'person_tags', 'tag_id', 'person_id', 'id');
end;

procedure TOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // BelongsTo reverses the sides of HasMany: the foreign key names the
  // TARGET column the query matches (person.id), the local key names THIS
  // entity's reference property (orders.person_id)
  BelongsTo('Person', TPerson, 'person', 'id', 'person_id');
end;

procedure TProfile.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;

procedure TTag.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;
```

Этот блок — `tests/readme_relations.pas`: его type-блок — интерфейс, его тела —
реализация; его компилирует тестовый проект, и `TTestReadme` проверяет, что он
объявляет ровно то, что говорит этот раздел.

Ленивая загрузка связи HasOne, HasMany или BelongsTo выполняет
`SELECT * FROM <target> WHERE <ForeignKey> = :<ForeignKey>` — HasMany добавляет
`ORDER BY id` — и привязывает значение локального ключевого свойства сущности.
Загрузка BelongsToMany присоединяет таблицу-отображение; объявление выше читается как

```sql
SELECT t.* FROM tags t INNER JOIN person_tags m ON t.id = m.tag_id
WHERE m.person_id = :person_id ORDER BY t.id
```

цель присоединяется по своей колонке `id`, а значение локального ключевого свойства
сущности (`id`) привязывается к колонке `ALocalColumn` таблицы-отображения. Каждый
идентификатор объявления BelongsToMany задан явно — ни один не выводится — и всё это
проверяется в момент объявления: `AMappingTable`, `AForeignKey`, `ALocalColumn`,
`ALocalKey` и `ATargetTableName` идут в SQL без кавычек и обязаны быть простыми
идентификаторами (буквы, цифры и подчёркивания, цифра не первая), а `ALocalColumn`
должна отличаться от `AForeignKey` — связующая таблица несёт ключ владельца и ключ
цели как две разные колонки; всё прочее поднимает `EdOpf` с именем нарушителя.
Остальные виды связей проверяют то, что интерполируют их собственные загрузки, так же:
`AForeignKey` и `ALocalKey` обязаны быть простыми идентификаторами и на
`HasOne`/`HasMany`/`BelongsTo` (пустой отказывает в момент объявления, а не ломает
первую загрузку), объявленная `ATargetTableName` идёт в `FROM` без кавычек и тоже
обязана быть простой — пустая продолжает разрешаться через реестр таблиц, как и всегда.
Обе формы стейтментов закреплены золотыми строками в `TTestRelationSelectBuilder`
(`tests/test_dopfrelations.pas`).

Каждая связь грузится только по запросу: сущность загружается без единой своей связи, а
`TdRelationInfo.LoadStrategy` — сохранённые метаданные (`lsLazy` по умолчанию), которые
ни один загрузчик не читает — `lsEager` ничего не меняет. Имя связи уникально в классе,
и метаданные, однажды построенные, окончательны: рецепт `ConfigureRelations` может
пере-объявить ту же связь (сущность, объявляющая связи в конструкторе, делает это в
каждом экземпляре), но новое имя — или другая связь под известным — поднимает `EdOpf`.

Загрузка:

- `LoadRelation('Orders')` грузит одну связь одной сущности — на сущностном OPF;
  обычный реляционный OPF принимает сущность первым аргументом — и `LoadAllRelations`
  грузит каждую объявленную связь. Уже загруженная связь остаётся как есть: вызов не
  выполняет запроса, так что чтобы прочитать связь из базы ещё раз, сначала идёт
  `UnloadRelation('Orders')`. Загруженное значение принадлежит сущности:
  `UnloadRelation` освобождает его раньше (ссылки, взятые до, становятся
  недействительными), и значение, сохранённое позднейшей загрузкой, заменяет предыдущее.
- `LoadRelationForList(List, 'Orders')` грузит связь для целого списка одним
  `SELECT ... WHERE <fk> IN (...)` на порцию не более 500 ключей и раскладывает строки
  по владельцам в памяти — лекарство от N+1. Перегрузка на уровне движка принимает
  `AMaxInParams` и `AKeyCaseInsensitive`: последнюю объявляйте для коллаций без учёта
  регистра (MySQL `*_ci`, SQLite `COLLATE NOCASE`), чтобы коллационно-равные ключи
  делили загруженные строки.
- `GetRelatedObject('Profile')` возвращает значение связи to-one сущности, а
  `GetRelatedObjectList('Orders')` — не владеющую копию её списка to-many; обе при
  незагруженной связи сначала загружают её. Возвращённый объект списка освобождайте
  свободно, но никогда — его элементы: значения остаются во владении сущности.
  `specialize TdGRelatedObjectHelper<T>.SafeCast` приводит значение to-one к целевому
  классу (nil для nil и для объекта другого класса), `SafeCastList` возвращает
  типизированное, не владеющее `TFPGObjectList<T>`-представление списка — элементы
  другого класса пропускаются — освобождать его — забота вызывающего.
  `demos/relations` строит на них типизированные `TFPGObjectList<T>`-аксессоры.
- `SaveWithRelations` пишет весь граф, который описывают загруженные значения связей.
  Сначала сохраняются цели BelongsTo (новая вставляется с чтением сгенерированного
  ключа, и ссылочное свойство владельца принимает этот ключ, если ещё не задано),
  затем главная сущность (правило вставки-обновления `Save`), затем цели HasOne и
  to-many-дети — в их незаданные внешне-ключевые свойства переносится ключ
  владельца, каждый сохраняется по собственному решению по ключу. Перенос заполняет
  только ещё не заданное свойство: ссылка (или внешний ключ), которую вызывающий
  задал намеренно, не перезаписывается — замена цели BelongsTo у владельца с уже
  заданной ссылкой сохранит новую цель, но владелец останется указывать на старую.
  Дети, отсутствующие
  в загруженном списке, не удаляются. Связь BelongsToMany синхронизирует link-таблицу
  с загруженным списком — семантика `.set()` в Django: недостающие пары добавляются,
  лишние удаляются по паре, существующие не трогаются; связь со значением nil не
  синхронизируется (не загружена, не назначена — нет намерения), пустой загруженный
  список — явное «связей нет». Цель, ключ которой остался неизвестен после записи,
  отказывает с `EdOpf`. Цели пишутся через statements, собранные по классу: они
  должны наследовать `TdRelationalEntity`, и session-OPF для класса цели не нужен.
  Под отложенной сессией в очередь ставится всё: дети — через их write-цели,
  синхронизация link-таблицы — одной записью фазы delete; diff пересчитывается на
  Flush и видит ключи, которые вставки этого же Flush только что прочитали (см.
  *Deferred writes*). Очередь держит записи в порядке, котором нужны ключи: пара
  регистрируется как зависимость, которую Flush учитывает до запуска (statement
  цели BelongsTo идёт до statement владельца, дети — после него, что бы ни было
  поставлено в очередь первым; упорядочивание одной пары не может сломать порядок,
  установленный более ранней парой); ребёнок, чьи значения не менялись с
  регистрации, записывается всё равно (его исполнитель несёт перенос внешних
  ключей, который flush по значениям не видит); а один ребёнок, разделяемый
  несколькими владельцами, отдаёт ключ каждому из них — два заказа над одной
  целью BelongsTo — это два вызова одной write-цели, а не два исполнителя,
  заменяющих друг друга. Откат ставит выполненные удаления обратно в порядке их
  исполнения, поэтому при повторном прогоне дети каскада по-прежнему удаляются
  раньше владельца.
- `DeleteWithCascade` удаляет строку сущности и, по объявленным связям, всё, что
  держится за неё в базе. Владелец обязан иметь ключ (незаданный отказывает с
  `EdOpf` — связи резолвятся по нему). Обход читает базу, а не загруженные значения
  связей: у каждой связи HasMany/HasOne с реляционной целью (`TdRelationalEntity`)
  загружаются строки за внешним ключом (тот же SELECT, что у ленивого загрузчика),
  обход идёт в глубину, удаление — в обратном порядке: первыми уходят самые глубокие
  строки, строка владельца — последней, через `Remove`. Каждая связь BelongsToMany
  удалённой строки очищает свои link-строки (целевые строки живут), цели BelongsTo
  не трогаются, связь с plain-целью оставляется правилам `ON DELETE` самой базы,
  строки, встреченные по двум путям, удаляются один раз, а цикл связей гасится
  множеством посещённых. Под отложенной сессией загрузки идут сразу, удаления
  ставятся в очередь — внуки, дети и владелец попадают в фазу delete именно в этом
  порядке, а порядок удалений — это порядок запросов на удаление: владелец,
  зарегистрированный в сессии задолго до каскада, всё равно удаляется последним;
  откат ставит их обратно в том же порядке, и повторный прогон снова удаляет
  детей раньше владельца.
  Когда важна атомарность — заверните вызов в транзакцию
  (`RunInTransaction` или сессия): каскад сам транзакциями не управляет.

Раздел ниже описывает `LoadWith` — опережающий JOIN связей HasMany/HasOne/BelongsTo
одним запросом; `BelongsToMany` грузится только ленивым и пакетным загрузчиками.

## Опережающая загрузка (JOIN)

`LoadWith` на реляционном OPF грузит список родителей вместе с их связями HasMany и
HasOne ОДНИМ запросом: каждая запрошенная связь добавляет ногу LEFT JOIN к выборке
родителей, и её колонки возвращаются под псевдонимами по имени связи (`d_Orders_id`, ...).
Псевдонимы остаются внутри лимита идентификаторов сервера: псевдоним длиннее
`dEagerAliasMaxLength` (63 байта по умолчанию — лимит PostgreSQL; уменьшите для сервера
с меньшим лимитом, Firebird 3 допускает 31) принимает индексную форму — таблица связи
становится `d_0`, колонка — `d_0_2` для третьей колонки первой связи. Родители создаются
вызовом (дедуплицируются по первичному ключу, упорядочиваются по нему) и добавляются в
список, как это делает `List`.

```pascal
persons := TPersonOpf.TEntities.Create;
opf.LoadWith(persons, ['Orders']);
// one query brings the persons and their orders; every person's Orders
// list is filled, an empty list for a person without orders - never nil
```

Необязательное условие фильтрует строки родителей; значения его параметров приходят
из объекта. Квалифицируйте колонки родителей именем таблицы, когда присоединённая
дочерняя таблица несёт колонку с тем же именем:

```pascal
params.Name := 'Waldir%';
opf.LoadWith(persons, ['Orders'], params, 'person.name like :name');
```

Семантика и пределы:

- Опережающим JOIN соединяются связи HasMany (один-ко-многим), HasOne (один-к-одному)
  и BelongsTo (многие-к-одному) — все три соединяют одну целевую таблицу по одной
  паре ключей (нога BelongsTo соединяет `ON` ключевую колонку цели = ссылочную
  колонку владельца, ровно как объявлено). У BelongsToMany односоединительной формы
  нет — грузите её `LoadRelationForList`, пакетным загрузчиком `WHERE ... IN (...)`
  одним запросом. Ребёнок BelongsTo грузится, как HasOne: принадлежит сущности, не
  отслеживается картой идентичности, первая подходящая строка побеждает.
- `LoadWith` читает связи из общих метаданных класса, поэтому класс сущности обязан
  наследовать `TdRelationalEntity`, и целевой класс каждой запрошенной связи тоже —
  обычные цели грузятся `LoadRelation` и `LoadRelationForList`.
- Никакие две колонки одной опережающей выборки не должны совпадать псевдонимом:
  связь `Orders` с колонкой `Archive_total` и связь `Orders_Archive` с колонкой `total`
  дают один и тот же `d_Orders_Archive_total`. Билдер отказывает такой паре через
  `EdSqlBuilder`, а не позволяет одному полю отвечать за две связи.
- Дети грузятся мелько: их собственные связи остаются незагруженными. Порядок детей
  внутри связи не гарантирован (один ORDER BY не может отсортировать все связи сразу);
  родители возвращаются потоком в порядке первичного ключа.
- Запрошенные связи помечаются загруженными, поэтому позднейшие вызовы `LoadRelation`
  для этих родителей не пере-запрашивают.
- HasOne с несколькими подходящими строками цели грузит только первую, как это делает
  по-сущностный `LoadRelation`; HasOne без подходящей строки оставляет значение
  незаданным.
- Под сессией перезагруженный родитель получает цель HasOne этой загрузки на месте
  прежней: связь наполняется с нуля, поэтому ссылка на прежнюю цель не переживает
  перезагрузку, а цель, чья строка исчезла, оставляет связь пустой.

## Типизированный критерий-API (фильтрация, упорядочивание, страницы)

Бизнес-коду не нужны SQL-строки для своих поисков: перегрузки `Find` и `List` принимают
объект `TdCriteria` и рендерят его в выборку — фрагмент WHERE, ORDER BY и LIMIT/OFFSET.
Строковые перегрузки `Find` с условием удалены в dOPF 4.0; поиск выглядит:

```pascal
crit := TdCriteria.Create;
try
  crit.Like('name', '%a%').OrderBy('id', False);
  opf.List(pers, crit);
finally
  crit.Free;
end;
```

Термины сравнения: `Eq`, `Ne`, `Gt`, `Gte`, `Lt`, `Lte`, `Like`,
`In_` (паскалевский список значений), `IsNull`, `IsNotNull`. Каждый термин соединяется
с предыдущими через AND; предшествующий вызов `Or_`/`And_` задаёт коннектор ровно для
следующего термина. AND связывает крепче OR, поэтому

```pascal
crit.Eq('id', 1).Eq('age', 2).Or_.Eq('id', 3).And_.Eq('age', 4);
```

рендерится как `id = 1 AND age = 2 OR id = 3 AND age = 4` — приоритет SQL, скобки
не нужны. `Group` встраивает другой объект критерия как член в скобках (он усыновляет
и освобождает аргумент):

```pascal
crit.Eq('id', 1).Group(TdCriteria.Create.Eq('age', 2).Or_.Eq('age', 3));
// id = 1 AND (age = 2 OR age = 3)
```

`OrderBy(field)` добавляет к списку ORDER BY (`AAscending = False` для DESC);
`Limit(count, offset)` добавляет постраничное предложение. Предложение —
`LIMIT n OFFSET m`: SQLite, MySQL/MariaDB и PostgreSQL принимают его как есть, а
SQLdb-брокер отказывает серверам с иной синтаксикой пагинации (Firebird, MSSQL,
Oracle, ...) через `EdQuery` — их путь явного SQL `Search` остаётся.

Значения всегда едут как связанные параметры (`:d_c0`, ...), никогда не интерполируются
в текст SQL; null или неприсвоенное значение поднимает `EdSqlBuilder`
(`IsNull`/`IsNotNull` выражают это), а имена полей обязаны быть простыми
идентификаторами — в SQL они доходят закавыченными (`FieldQuote`).

Примечания:

- Объект критерия принадлежит вызывающему — OPF никогда не освобождает переданный
  объект, как и params-объект `Search`. Исключение — `Group`: он усыновляет и
  освобождает свой аргумент, поэтому принимает прикованный `TdCriteria.Create` прямо
  в вызове.
- `Find(entity, criteria)` наполняет сущность, `Find(entity, list, criteria)` наполняет
  обе, `List(list, criteria)` наполняет список; сущностные обёртки (OPF,
  специализированный над одной сущностью) берут те же перегрузки без аргумента-сущности.
- Критерий nil — полная выборка: перегрузки `Find`/`List` понимают его как «без
  фильтра» и читают каждую строку — стейтмент тот же, что рендерит пустой
  `TdCriteria` (без WHERE, без ORDER BY, без LIMIT). Пустой объект критерия несёт
  ровно тот же смысл, две формы никогда не расходятся.
- Явный SQL держит свои точки входа `Search`/`List`: стейтмент, который критерий-API
  выразить не может, идёт туда, а не в `Find`.
- Демка `demos/query` пользуется критерий-API без единой SQL-строки.

### Count и Exists

`Count(criteria)` отвечает числом строк, которые выбирает критерий —
`select count(*) from <table>` поверх WHERE критерия, прочитанное как Int64.
`Exists(criteria)` отвечает, есть ли хоть одна подходящая строка —
`select 1 from <table>` поверх того же WHERE, сознательно без предложения LIMIT,
чтобы стейтмент оставался портируемым на диалекты, чью пагинацию брокер отказывает.
Правило nil из Find/List действует на обе: nil (или пустой критерий) — вся таблица.

```pascal
crit := TdCriteria.Create;
try
  crit.Like('name', '%a%');
  WriteLn('Matches: ', opf.Count(crit));
  WriteLn('Any match: ', opf.Exists(crit));
finally
  crit.Free;
end;
```

Оба несут все флейворы OPF — обычные и реляционные OPF, сущностные фасады и сессийные
OPF наследуют их — и привязки критериев едут с переключателем UseUtf8, как всякое
критериальное чтение. Оба — чтения: транзакция не требуется, и identity map сессии
они не трогают.

### Страницы

`Page(list, criteria, pageIndex, pageSize, total)` — это Count и страница одним
вызовом: выполняются два стейтмента — `select count(*)` кладёт число строк where в
`total`, затем постраничная выборка наполняет `list` поверх того же where, order by
критерия и limit-предложения брокера (`LIMIT pageSize OFFSET (pageIndex-1)*pageSize`).
Результат True, когда страница несёт строки; страница за последней — пустой False,
при этом total всё равно посчитан.

```pascal
crit := TdCriteria.Create;
try
  crit.OrderBy('id');
  PageIndex := 1;
  while opf.Page(pers, crit, PageIndex, 50, Total) do
    Inc(PageIndex); // Total comes back with the first call
finally
  crit.Free;
end;
```

`pageIndex` и `pageSize` обязаны быть 1 или выше — всё, что ниже, отказывает через
`EdOpf` с именем аргумента — и критерий, уже несущий `Limit`, тоже отказывает: рамка
страницы — единственный лимит стейтмента, никогда не тихая перезапись. На диалектах,
чью пагинацию брокер отказывает (Firebird, MSSQL, Oracle, ...), постраничный стейтмент
отказывает, как отказывает критериальный `Limit` — путь явного SQL `Search` остаётся.
Выборка без order by не несёт страничного контракта: упорядочивайте критерий, когда
страницы должны быть стабильными.

## Nullable-типы

NULL и «пусто» — разные вещи: колонка `Amount` может держать `NULL` и может держать `0`.
Магическое угадывание удалённого переключателя `Nulls` (свойство, равное 0/'', писалось
как NULL, что делало хранение настоящего 0 невозможным) ушло; явность приносят
nullable-обёртки:

```pascal
uses dNullable;

type
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
    FAmount: TdNullableInt; // the entity owns the wrapper
    function GetAmount: TdNullableInt;
    procedure SetAmount(AValue: TdNullableInt);
  public
    destructor Destroy; override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Amount: TdNullableInt read GetAmount write SetAmount;
  end;

destructor TPerson.Destroy;
begin
  FAmount.Free; // the entity owns its wrapper
  inherited;
end;

function TPerson.GetAmount: TdNullableInt;
begin
  if FAmount = nil then
    FAmount := TdNullableInt.Create; // bare: HasValue = False, i.e. NULL
  Result := FAmount;
end;

procedure TPerson.SetAmount(AValue: TdNullableInt);
begin
  if AValue = FAmount then
    Exit; // assigning the current wrapper back must not free it
  FAmount.Free; // the setter frees the wrapper it replaces
  FAmount := AValue;
end;
```

Обёртки (юнит `dNullable`): `TdNullableInt` (Integer), `TdNullableInt64`,
`TdNullableBool`, `TdNullableFloat` (Double), `TdNullableStr` (string), `TdNullableDate`,
`TdNullableTime` и `TdNullableDateTime` — published-специализации
`generic TdNullable<T>`. Присвоение `Value` помечает обёртку (`HasValue := True`),
`Clear` сбрасывает (`HasValue := False`, хранимое значение обнуляется),
`TdNullable.Create(x)` строит помеченную.

Семантика отображения (юнит `dUtils`, все пути чтения и записи):

- Запись (`Add`, `Modify`, наполнение датасета): `HasValue = False` — и nil-обёртка,
  чей геттер ещё не вызывался — едут как **NULL**. `HasValue = True` едет как значение,
  и настоящий **0 остаётся 0**, пустая строка остаётся пустой строкой: ничто не
  отображает сентинелы в NULL.
- Чтение (`Get`, `Find`, `List`, `LoadWith`, пакетные загрузчики): NULL-колонка даёт
  `HasValue = False` (хранимое `Value` обнуляется, поэтому обёртка читается обратно
  детерминированно); значение даёт `HasValue = True` плюс `Value`.

Примечания:

- Свойство-обёртка обязано быть **published**, чтобы отображаться, как всякое свойство
  сущности. Обёртки также работают сами по себе как простое nullable-хранилище, без OPF.
- **Сущность владеет своими обёртками** (см. договор владения): ленивый геттер создаёт,
  сеттер освобождает заменяемую обёртку, деструктор освобождает текущую. Отображение
  считает nil-обёртку NULL — оно никогда не создаёт, не освобождает и не заменяет
  обёртку.
- Детекция — `InheritsFrom(TdNullableValue)`: собственный подкласс
  `specialize TdNullable<T>`, пере-публикующий `Value`, отображается так же, когда
  разновидность его `Value` — одна из поддерживаемых (Integer, Int64, Boolean,
  Double/string и семейство дата/время). Обёртка с неотображаемым внутренним видом
  пропускается отображением в обе стороны, nil-обёртка или нет (когда экземпляра ещё
  нет, решает объявленный тип свойства): записи не посылают за неё значения (колонка
  хранит своё умолчание, свежий параметр едет как NULL), чтения никогда не трогают
  обёртку.

## UseUtf8

`UseUtf8` — переключатель OPF и запроса (`Opf.UseUtf8 := True;` — запрос передаёт его
своему брокеру). Он решает, как строковые значения едут между сущностью и датасетом в
каждом пути отображения (`dGetFields`/`dSetFields` и параметровые близнецы юнита
`dUtils`):

- По умолчанию `False` копирует строку как есть, байт в байт.
- `True` конвертирует на границе, так что строковые свойства сущности несут UTF-8:
  чтение прогоняет строку поля (или параметра) через `UTF8Encode` в свойство, запись
  прогоняет свойство через `UTF8Decode` в поле/параметр. Сторона датасета — простой
  `string` в системной кодовой странице по умолчанию: `UTF8Decode` записи даёт
  `UnicodeString`, и его конверсия в `string`, которую принимает поле или параметр,
  оседает в той кодовой странице — символ, который она не может представить
  (кириллица на западной Windows, скажем), замещается там и не возвращается при
  чтении. С UTF-8 как системной кодовой страницей по умолчанию не теряется ничего.
  Строковые nullable-обёртки едут тем же путём.

```pascal
opf.UseUtf8 := True; // the entity's string properties carry UTF-8 from here on
```

## Сессии и владение

`TdSQLdbSession` — единица работы: один владелец OPF-экземпляров, которые нужны
куску бизнес-кода, плюс область транзакций, в которой они работают.

```pascal
type
  // one alias per entity class - the typed entry point of the session
  TPersonOpf = specialize TdGSQLdbSessionOpf<TPerson>;

var
  Sess: TdSQLdbSession;
  Opf: TPersonOpf;
begin
  Sess := TdSQLdbSession.Create(con);
  try
    Opf := TPersonOpf.Create(Sess); // cached by entity class
    Opf.Entity.Name := 'Waldir';
    Opf.Add;
    Sess.Commit; // StartTransaction / Commit / Rollback / RunInTransaction
  finally
    Sess.Free; // frees every OPF it handed out
  end;
end;
```

- `TdSQLdbSession.Create(connection)` — сессия не находится во владении соединения;
  освобождайте её, когда единица работы закончилась. Соединение остаётся открытым
  для следующей.
- OPF приходит из `TPersonOpf.Create(Sess)` и создаётся без владельца: сессия — его
  единственный владелец. Имя таблицы приходит из `TdTableRegistry` (имя класса без
  ведущей буквы, когда класс не зарегистрирован).
- **Один OPF на класс сущности на сессию.** Второй `TPersonOpf.Create` над той же
  сессией поднимает `EdOpf`; всё идёт через закэшированный экземпляр. Две сессии над
  одним соединением держат свои OPF.
- Типизированная точка входа — алиас специализации, а не метод `Sess.Opf<TPerson>`:
  FPC 3.2.2 не поддерживает generic-методы, и generic-рутина-аксессор с ограничением
  класса не может повторить своё forward-объявление в implementation. Реляционный
  флейвор `TdGSQLdbRelationalSessionOpf<T: TdRelationalEntity>` существует для
  сущностей со связями.
- Транзакционные методы (`StartTransaction`, `Commit`, `Rollback`, `InTransaction`,
  `RunInTransaction`) делегируют соединению, поэтому модель транзакций следующего
  раздела действует без изменений.
- Соединение, разрушенное раньше сессии, замечается через free-уведомление:
  закэшированные OPF сбрасываются, и каждый позднейший вызов сессии поднимает
  `EdOpf` — мёртвая сессия отвечает, но не касается висячего соединения.

### Identity map

Сессийный OPF держит identity map (`TdIdentityMap`): один живой экземпляр на строку
базы на сессию. Что бы ни грузило строку — `List`, `Find`, загрузчики связей,
`LoadWith` — выдаётся тот же экземпляр, и его состояние освежается из свежего
результата запроса: строка выигрывает состояние, карта выигрывает идентичность.
Карта владеет каждым отслеживаемым экземпляром до смерти сессии:

- списки, которые наполняет сессийный OPF, перестают владеть — их освобождение
  никогда не освобождает экземпляры, это делает сессия. Не освобождайте
  отслеживаемый сессией экземпляр сами и не держите ссылки дольше сессии;
- `Add` отслеживает вставленную строку сразу (как заглушку, которую первая загрузка
  переполнит), поэтому последующие загрузки разрешаются в один экземпляр — разве что
  ключ строки неизвестен (вставка, опустившая первичный ключ, который брокер не может
  сообщить): тогда не отслеживается ничего, и первую загрузку создаёт экземпляр строки;
- `Remove` выселяет запись поиска строки — позднейшая загрузка создаёт свежий
  экземпляр, а удалённый остаётся живым до конца сессии (ссылки, выданные раньше,
  остаются действительными);
- одно-сущностные `Find`/`Get` наполняют переданный объект, как везде, и держат
  отслеживаемый экземпляр синхронным от той же строки — переданный объект остаётся
  вашим;
- строки без ключа (NULL-колонка ключа, явный SQL, не проецирующий первичные ключи)
  грузятся свежими экземплярами каждый раз — пустая строка — не «без ключа»: `''` —
  ключ как всякий другой, `Add` отслеживает его и `Remove` выселяет под тем же ключом,
  каким его находит загрузка;
- дети to-many и загруженные строки отслеживаются; цели HasOne/BelongsTo — нет:
  ими владеет сущность, как говорит договор ниже.

Вне сессии ничего не меняется: каждый OPF над голым соединением сохраняет
немедленное, владеющее поведение, описанное ниже.

### Отложенная запись: Flush и Apply

Сессия может и придержать записи: поставьте `Deferred := True`, и её OPF ставят
вызовы `Add`/`Modify`/`Remove` в очередь вместо немедленного выполнения SQL
(по умолчанию остаётся немедленная — пока вы не включите, ничего не меняется).
Очередь живёт на сессии рядом с identity map, и `Flush` проигрывает её: поставленные
в очередь вставки, затем грязно-проверенные сущности (только те, чьи значения
отличаются от снимка, снятого при регистрации), затем удаления. Каждая фаза идёт
в порядке, в который Flush отсортировал очередь, — сначала зависимости,
зарегистрированные related-записями, между ними порядок постановки в очередь, —
поэтому записи с зависимостями по внешним ключам между
собой держатся — родитель, поставленный в очередь раньше ребёнка, вставляется первым,
ребёнок, поставленный раньше родителя, удаляется первым, цель BelongsTo
обновляется до того, как statement владельца прочтёт переносимую ею ссылку. Записи,
которые события записи (`OnUpdating`/`OnUpdated`) создают посреди flush, уходят
на следующий Flush, где бы в очереди они ни стояли; обслуживание identity map
срабатывает на Flush, когда
запись действительно происходит.

```pascal
Sess := TdSQLdbSession.Create(con);
try
  Sess.Deferred := True; // opt-in: from here on Add/Modify/Remove queue
  Opf := TPersonOpf.Create(Sess);

  Opf.Entity.Name := 'Waldir';
  Opf.Add; // queued, no SQL yet

  Pers := TPersonOpf.TEntities.Create;
  try
    Opf.List(Pers);              // loads are not deferred
    Sess.Track(Pers[0]);         // dirty-check membership: snapshot NOW
    Pers[0].Name := 'Changed';   // the flush writes exactly this delta
    Sess.Flush;                  // INSERT + one UPDATE
    Sess.Commit;                 // or Sess.Apply = Flush + Commit
  finally
    Pers.Free; // non-owning, the session keeps the instances
  end;
finally
  Sess.Free; // unflushed work dies with the session
end;
```

Правила, подробно:

- **Сначала зарегистрируйте, потом редактируйте.** `Sess.Track(entity)` (и
  поставленный в очередь `Update`) снимает снимок published-значений сущности в момент
  регистрации; что меняется после — та грязь, которую пишет `Flush`. Неизменённая
  сущность не производит UPDATE вовсе — грязная проверка сравнивает значения, поэтому
  перечитывание идентичной строки никогда не выглядит изменением, и NULL
  (nullable-обёртки) отличим от пустого значения. Грязное обновление пишет только
  неключевые колонки, как обычный `Modify`.
- Одна запись на сущность: повторный `Track` не добавляет ничего, явная операция
  заменяет отложенную, `Update` строки, которую сессия ещё не вставляла, остаётся
  вставкой, `Track` поверх отложенной операции сохраняет ту операцию (и её
  исполнитель), а `Delete` ещё не записанной вставки убирает запись вовсе. `Delete`
  загруженной строки ставит в очередь обычный DELETE.
- Класс сущности обязан иметь сессийный OPF **к моменту регистрации**
  (`Sess.Track/Insert/Update/Delete` иначе отказывают); отложенному пути `Opf.Add`
  такой всегда есть — его собственный.
- `Flush` не ведёт своего управления транзакциями: модель транзакций действует без
  изменений. Под строгим умолчанием flush отказывается обычным `EdQuery`, пока вы не
  вызовете `StartTransaction` — очередь остаётся целой для повторной попытки; в режиме
  совместимости записи идут в неявную транзакцию.
- Сбой прерывает flush, и то, что ещё не успело выполниться, остаётся в очереди.
  Что происходит со сбойной записью, зависит от того, выполнился ли её стейтмент:
  невыполненный стейтмент (база отказала, `OnUpdating` поднял) оставляет запись в
  очереди — повторная попытка его выполнит. Сбой *после* выполнения стейтмента
  (`OnUpdated` поднял, обратное чтение ключа провалилось) считает запись сделанной:
  ошибка всё равно всплывает из `Flush`, запись закрывается как исполненная, identity
  map уже актуален, и следующий `Flush` никогда не повторит тот стейтмент.
- События записи (`OnUpdating` до стейтмента, `OnUpdated` после него) могут работать
  с сессией, пока идёт flush. Сущности, которые они ставят в очередь заново, идут на
  следующем `Flush`. На записываемой сущности их изменения вступают в силу сразу:
  `Delete` заменяет идущую вставку (фаза удалений того же `Flush` уберёт строку), а
  свойство, изменённое `OnUpdated`, **не** записывается стейтментом, который его
  поднял — сущность остаётся меримой против значений, которые тот стейтмент записал,
  поэтому следующая грязная проверка запишет изменение (для вставки это тот же
  `Flush`: его фаза грязной проверки следует за вставками). Откат сессии, её
  повторный flush (`Flush`/`Apply`) или открытие области транзакции
  (`RunInTransaction`) изнутри собственного flush отказывают через `EdOpf`.
- `Apply` — это `Flush` + `Commit`; flush пустой очереди без активной транзакции —
  явный `EdOpf`, а не тихий no-op.
- `Rollback` (и смерть сессии) чистит очередь без записи. Откат также возвращает
  удалённые строки, и записи их identity map вместе с ними — позднейшая загрузка всё
  ещё разрешается в один экземпляр на строку, в тот, что отслеживался до удаления:
  строка, вставленная под тем же ключом до отката, забирала запись — и уступает.
- Область, которая откатывается, вместо этого сохраняет очередь. Что её тело ни
  flush-нуло — или `Flush`, упавший на стейтменте, — было записано в транзакцию,
  которую откат отменил, поэтому выполненные стейтменты снова отложены, и повтор
  области проигрывает их: вставка или обновление — та операция, которой была (меримая
  против имевшихся значений), удаление ставится в очередь заново. Работа, которую
  область не flush-нула, не тронута. Две позднейшие регистрации встают на пути этого:
  `Delete`, зарегистрированный после стейтмента, записавшего сущность (откаченная
  вставка оставляет ему нечего удалять), и регистрация для сущности, чьё удаление
  область выполнила. Область, нашедшая открытую транзакцию — присоединённую или
  усыновлённую — откатывает её всю, поэтому то, что ранние flush-ы записали в эту
  транзакцию, тоже возвращается в очередь.
- `Commit` сессии увольняет эти записи вместе с записями выселений (собственная
  область делает это на своём коммите).
- Транзакция может кончиться без сессии — коммитом прямо через соединение — и то,
  что она записала, всё равно окончательно: ничто из этого не может вернуться при
  позднейшем откате. Каждая запись обоих журналов несёт транзакцию, в которой была
  сделана. Соединение знает ту транзакцию подсчётом виденных им концовок (оно
  отмечает состояние транзакции до и после каждого стейтмента своих запросов и в
  собственных транзакционных вызовах). Сессия увольняет записи закончившихся
  транзакций, где бы ни взглянула — на `Flush`, `Rollback` и начале области — и откат
  возвращает записи только той транзакции, которую он заканчивает: строка, удалённая
  в закоммиченной транзакции, остаётся выселенной, flushed-стейтмент никогда снова не
  ставится в очередь. Сбойная область возвращает лишь то, что закончил выполненный
  ею откат: транзакция, которую её тело закоммичило само, остаётся закоммиченной,
  даже если область падает.
  Невидимо: транзакция, законченная и начатая заново стейтментами в обход запросов
  dOPF между ними — сессия принимает их за одну. Откат прямо через соединение тоже
  не сверяется — строки возвращаются, а их записи identity map и отложенные
  стейтменты — нет: пользуйтесь `Rollback` сессии или её областями.
- Не освобождайте сущность, которая ещё в очереди: записи ссылаются на экземпляры
  до `Flush`/`Rollback`/конца сессии.
- Раннее освобождение сессийного OPF уносит его работу с ним — отложенные записи и
  журналы того, что он flush-нул в ещё открытую транзакцию (откат вернул бы их):
  записи вызывают собственные методы записи OPF и не должны переживать его.
  Экземпляры сущностей сами остаются сессии. Работа других сессийных OPF выживает.
- `SaveWithRelations` следует `Deferred`, как `Add`/`Modify`: под отложенной сессией
  он регистрирует запись главной сущности — вставку, или обновление, которое грязная
  проверка меряет, как отложенный `Update` (так что сначала регистрация, потом
  правка) — а `Flush` исполняет весь граф: записи детей и синхронизации link-таблиц
  ставятся в очередь так же, а пары ключей регистрируются как зависимости
  (цель BelongsTo до владельца, дети после, неизменившийся ребёнок записывается
  всё равно — его исполнитель несёт перенос внешних ключей). `DeleteWithCascade`
  ставится в очередь
  через реляционные OPF тем же образом: загрузки идут сразу, удаления детей и
  очистки link-строк — в очередь, строка владельца уходит последней. Сама сессия
  не имеет методов `SaveWithRelations`/`DeleteWithCascade`: вызывайте их на
  реляционном entity-OPF, который сессия выдала.

### Договор владения

Кто что освобождает, по всему dOPF:

- **Сессия владеет выданными ею OPF.** Освобождение сессии освобождает их;
  освобождение соединения раньше безопасно (см. выше); раннее освобождение OPF
  своими руками дозволено — кэш сбрасывает его тем же уведомлением и никогда не
  выдаёт освобождённый объект.
- **OPF владеет своей `Entity`** (`TdGEntityOpf.Entity`): освобождается с OPF,
  заменяется тем, кто присваивает свойство.
- **Соединение владеет OPF, созданными по-старому** (`TOpf.Create(con, 'person')`):
  те OPF — компоненты соединения и умирают с ним — не освобождайте их потом.
  Внутренний запрос OPF принадлежит самому OPF, поэтому соединение, разрушенное
  раньше своих OPF, больше не может освободить запрос у них за спиной (раньше это был
  двойной free при неудачном порядке разрушения).
- **Сущность владеет своими загруженными связями** (`TdRelationalEntity`): цель
  HasOne и списки HasMany/BelongsToMany сущности освобождаются с сущностью,
  заменяются при перезагрузке и освобождаются раньше `UnloadRelation` — ссылки на
  список, взятые раньше, становятся недействительными, следующая загрузка
  запрашивает снова. Под сессией списки не владеют своими элементами: детьми владеет
  identity map, поэтому выгрузка освобождает список, пока дети остаются живыми
  (отслеженными) в сессии.
- **Сущность владеет своими nullable-обёртками** (`TdNullable*`): создаются ленивым
  геттером сущности, освобождаются и заменяются сеттером свойства, освобождаются с
  сущностью. Отображение считает nil-обёртку NULL — оно никогда не создаёт, не
  освобождает и не заменяет обёртку.
- **`GetRelatedObjectList` возвращает не владеющую копию** списка сущности:
  освобождайте возвращённый объект списка свободно, никогда — его элементы: они
  остаются с сущностью.
- **Список `TEntities` владеет своими сущностями** вне сессии:
  `Find`/`List`/`LoadWith` добавляют свежесозданные строки, и `TFPGObjectList`
  освобождает их со списком. Исключение — списки, которые наполняет сессийный OPF:
  они возвращаются не владеющими, экземплярами владеет identity map (см. выше).
  `SafeCastList` возвращает не владеющее типизированное представление — освобождайте
  представление, не его элементы.
- Не держите ссылки дольше смерти их владельца: после `UnloadRelation`, после
  освобождения сущности, после освобождения сессийного OPF. Безопасный паттерн —
  перезапросить (`GetRelatedObject` перезагружает) или освобождать владельцев в
  обратном порядке раздачи.

Демка `demos/session` прогоняет сценарий через сессию, включая откаченную единицу
работы, без единого `Opf.Free`.

## Транзакции

Все запросы коннектора делят одну транзакцию, и с FPC SQLdb она стартует неявно
первым стейтментом: прочитайте строку — транзакция уже открыта.

С dOPF 4.0 записи требуют явной транзакции (см. StrictTransactions ниже): `Add`,
`Modify`, `Remove` и `Query.Execute` исполняют свой SQL внутри открытой вами
транзакции, а `Apply` вытесняет накопленные обновления запроса (если есть) и
коммитит её. Модель:

- `StartTransaction` усыновляет неявно стартованную транзакцию (поднять
  `EdConnection` может только транзакция, которую вы открыли сами), поэтому явная
  единица работы может начаться в любом месте сессии.
- Транзакционные методы на стороне запроса (`Apply`, `ApplyRetaining`, `Undo`,
  `UndoRetaining`, `Commit`, `Rollback`) требуют активной транзакции; в строгом
  режиме её отсутствие поднимает `EdQuery`, в режиме совместимости они игнорируются
  с предупреждением в лог.
- `Connection.CommitIfActive` закрывает неявную транзакцию, которую мог открыть
  читающий запрос; при отсутствии активной это no-op.
- `Connection.TransactionsEnded` считает транзакции, чей конец соединение видело:
  оно отмечает состояние транзакции до и после каждого стейтмента своих запросов и
  в собственных транзакционных вызовах. Сессия штампует записи своих журналов тем
  же счётом, поэтому её откат возвращает записи только заканчиваемой им транзакции
  (см. *Deferred writes*).

Явная единица работы:

```pascal
con.StartTransaction;
try
  opf.Add;
  opf.Modify;
  opf.Apply; // commits
except
  con.Rollback;
  raise;
end;
```

Помощник-область без boilerplate try/except:

```pascal
type
  TOrdersForm = class(TForm)
    procedure SaveAll;
  end;

procedure TOrdersForm.SaveAll;
begin
  opf.Add;
  opf.Modify;
end;

con.RunInTransaction(@SaveAll); // atomic: Commit on success, Rollback on error
```

Когда транзакция уже активна, что с ней делает `RunInTransaction`, зависит от того,
кто её открыл:

- **Явная** транзакция — открытая `StartTransaction` или внешним `RunInTransaction`
  — присоединяется: колбэк работает внутри неё, ошибка откатывает всю транзакцию,
  а при успехе она остаётся открытой для коммита её владельцем.
- **Неявная** транзакция — та, что SQLdb открывает первым стейтментом, так что
  чтение до области оставляет её открытой — усыновляется: область делает её своей
  и коммитит при успехе, ошибка откатывает. Коммитить её больше никому: у неявной
  транзакции нет владельца.

В любом случае обещание держится — Commit при успехе, Rollback при ошибке:
транзакция, которую область открыла или усыновила, коммитится к возвращению области,
присоединённая коммитится её владельцем, и ни одна запись не остаётся в открытой
транзакции, которую некому коммитить. Отсутствующий колбэк поднимает `EdConnection`.

### StrictTransactions

С dOPF 4.0 это умолчание: каждая запись требует явной транзакции. `Add`, `Modify`,
`Remove`, `Query.Execute`, flush-ы накопленных обновлений `Query.Apply`,
`Query.ApplyRetaining` и `Query.ApplyUpdates`, и записи датасета `Query.Post` /
`Query.Delete` (они пишут напрямую, когда у SQLdb включён `sqoAutoApplyUpdates`)
поднимают `EdQuery`, пока вы не вызовете `StartTransaction` или `RunInTransaction`
(коммит без активной транзакции тоже становится ошибкой `EdQuery`). `Query.Open` и
`Active := True` отвергают стейтменты, чьё ведущее ключевое слово — глагол записи
(включая PostgreSQL `insert ... returning`); текст SQL не разбирается, поэтому
запись, завёрнутая в CTE, не обнаруживается — гоняйте такие стейтменты через
`Query.Execute`. Чтения работают без транзакции, как прежде.

Поставьте

```pascal
con.StrictTransactions := False;
```

чтобы вернуть историческое поведение: записи идут в неявной транзакции, открыли вы
её или нет.

## DDL и миграции

Те же метаданные, из которых строятся стейтменты, могут строить схему:
`TdGCreateTableBuilder` рендерит `CREATE TABLE` таблицы, `TdSQLdbMigrator` ведёт
версионированные миграции, одиночные DDL-стейтменты и diff схемы через обычный
путь запросов соединения. Три диалекта — SQLite, PostgreSQL и MySQL,
классифицируемые по подстроке типа коннектора (`dDialectOfConnector`); любой другой
тип коннектора отказывается с именованной ошибкой. Diff схемы читает существующую
схему тоже по диалектам: `PRAGMA table_info` дома, `information_schema` на серверах,
привязанная к действующей базе. Диалектное поведение закреплено золотыми строками и
двойниками брокера в `tests/test_migrator.pas` и `tests/test_schema_diff.pas` — ни
один живой сервер PostgreSQL/MySQL не задействован. Раздел прогоняется
`tests/test_ddl.pas`, `tests/test_migrator.pas`, `tests/test_schema_diff.pas`,
демкой `demos/ddl` и демкой `demos/ddl_diff`.

### CREATE TABLE из сущности

Билдер читает объект таблицы, которым пользуется OPF: колонки — published-свойства,
которые путь INSERT пишет и читает — тот же фильтр `IgnoredFields` / `WatchedFields`,
но первичные ключи остаются, DDL без них бессмыслен. Типы колонок — те, что несёт
отображение значений (`dColumnTypeSql`), по диалектам:

| Свойство | SQLite | PostgreSQL | MySQL |
|---|---|---|---|
| `Integer` | `INTEGER` | `INTEGER` | `INT` |
| `Int64`, `QWord` | `INTEGER` | `BIGINT` | `BIGINT` |
| `Boolean` | `INTEGER` | `BOOLEAN` | `BOOLEAN` |
| `Double`, `Single`, `Currency` | `REAL` | `DOUBLE PRECISION` | `DOUBLE` |
| `TDateTime` / `TDate` / `TTime` | `timestamp` / `date` / `time` | те же объявленные слова | `DATETIME` / `DATE` / `TIME` |
| `string`, `Char` | `TEXT` | `TEXT` | `TEXT` |
| перечисления, наборы | `TEXT` (списки идентификаторов, как их пишет отображение) | `TEXT` | `TEXT` |
| `TdNullableInt` … `TdNullableTime` | тип обёрнутого значения, nullable | то же | то же |

Семейство дата/время несёт свои объявленные слова на SQLite и PostgreSQL —
объявленный тип решает, как соединение читает поля обратно (`AsDateTime` на колонке
`REAL` отказывается). MySQL берёт `DATETIME` для timestamp-вида: его родной
`TIMESTAMP` несёт семантику UTC и пол 1970 года. Драйвер привязывает семейство с
секундной точностью на SQLite, поэтому досекундные части там не выживают в круговом
рейсе (тесты закрепляют ту гранулярность).

Обычные свойства — `NOT NULL` — с 4.0 NULL несёт только nullable-обёртка —, обёртки
nullable. Одиночный целочисленный первичный ключ становится генерируемым ключом,
единственной формой колонки, над которой работает обратное чтение ключа `Add`, и
каждый диалект произносит своё: SQLite — алиас rowid (`id INTEGER PRIMARY KEY`),
PostgreSQL — SQL-стандартная identity (`id INTEGER|BIGINT GENERATED BY DEFAULT AS
IDENTITY PRIMARY KEY` — `BY DEFAULT` допускает ключ, назначенный рукой, чего хочет
`AIgnorePrimaryKeys`, и брокер читает последовательность через `lastval()`),
MySQL — `AUTO_INCREMENT` (`LAST_INSERT_ID()` у брокера уже есть). Составной или
нецелочисленный ключ падает в табличное ограничение `PRIMARY KEY (a, b)` и не
получает генерируемого ключа (составные ключи назначаются рукой), и колонки того
ограничения — `NOT NULL` каким бы ни был их вид — nullable-обёртка в роли ключа
включена, поскольку SQLite пропускает NULL через не-INTEGER колонку `PRIMARY KEY`.
Рендер держит тот договор сам: `RenderColumns` навязывает `NOT NULL` членов ключа,
что бы ни говорил def (ручной def, забывший флаг, всё равно даёт документированную
форму), и члены ограничения обрезаются и обязаны быть названными — `a,,b`
отказывается с `Primary key column list must not carry an empty name.`, а не
рендерит сломанное ограничение. Фильтры никогда не выкидывают колонку первичного
ключа — ограничение или алиас rowid назвали бы отсутствующую колонку — и ключ, не
называющий ни одного published-свойства, отвергается с его именем до рендера
колонок.

Ключ, исключённый фильтрами, допускается только как алиас rowid: SQLite назначает
его сама, а путь INSERT умышленно оставляет его за бортом — это и есть случай
генерируемого ключа. Составной или нецелочисленный ключ, названный `IgnoredFields`
или не вошедший в непустой `WatchedFields`, отвергается с его именем
(`Primary key column "..." is excluded by IgnoredFields/WatchedFields`): путь INSERT
оставил бы колонку `NOT NULL` без значения, и `Add` не смог бы вставить строку в
таблицу, построенную билдером. Свойство, которого не несёт отображение, отвергается
с его именем вместо позднейшего падения на непривязанном параметре.

`AFieldQuote` закавычивает имена колонок, как в каждом билдере. Имя таблицы никогда
не закавычивается (см. FAQ), поэтому таблица, созданная билдером, — таблица, к
которой обращаются стейтменты — и имя обязано быть простым идентификатором, правило
имен полей критериев: буква или подчёркивание первыми, затем буквы, цифры и
подчёркивания. Пробел, кавычка или точка с запятой закончили бы имя и начали бы
что-то другое, поэтому всякое иное имя отказывается с именем (`Table name must be a
plain identifier: "..."`) от `Sql` и `Build` одной и той же проверкой. Для
nil-таблицы оба отвечают пустой строкой — строить нечего, и `ExecuteDdl` отказывает
пустой стейтмент.

Использование, из `demos/ddl` (демка компилирует эти строки):

```pascal
type
  TPersonTable = specialize TdGTable<TPerson>;
  TPersonDdl = specialize TdGCreateTableBuilder<TPersonTable>;
  Topf = specialize TdGSQLdbEntityOpf<TPerson>;
...
  tbl := TPersonTable.Create;
  tbl.Name := 'person';
  mig.ExecuteDdl(TPersonDdl.Sql(tbl));
```

`Build`, экземплярный метод семейства, рендерит форму `CREATE TABLE IF NOT EXISTS`
через свой Boolean-аргумент, по умолчанию выключенный на этом типе. У флага нет
собственного смысла в семействе — каждый билдер называет его, — и абстрактный
`TdSqlBuilder.Build` ставит его в True: вызов через базовый тип рендерит форму
`IF NOT EXISTS`, поэтому билдеры используются через их собственные типы.

### Внешние ключи и таблицы-отображения из связей

Объявления связей, которые читают загрузчики, строят и референциальную часть схемы.
`TdMetadataRegistry` разрешает их в структуры `TdTableDef`/`TdForeignKeyDef`
(`core/dsqlbuilder.pas`), и `TdCreateTableSql.Render` — единственная точка рендера,
которой пользуется сам билдер `CREATE TABLE` — рендерит их (`tests/test_ddl.pas`
закрепляет SQL):

- `EntityForeignKeys(EntityClass)` отвечает одним
  `FOREIGN KEY (<local key property>) REFERENCES <target table>(<foreign key>)` на
  каждое объявление `BelongsTo` собственной карты класса, в порядке объявления, без
  предложений действий — `NO ACTION` — умолчание SQL и намеренное: родитель с детьми
  падает громко, вместо тихого каскада или обнуления. `HasMany`/`HasOne` кладут свой
  внешний ключ в целевую таблицу только через собственный `BelongsTo` той цели —
  набор приходит из собственных объявлений класса, детерминированно; класс без связей
  BelongsTo отвечает пустым массивом.
- `LinkTableDef(OwnerClass, 'Tags')` отвечает определением `CREATE TABLE`
  таблицы-отображения за связью BelongsToMany: обе ключевые колонки `NOT NULL` (их
  типы — из ключевых свойств каждой стороны — свойство `ALocalKey` владельца и `id`
  цели, колонка, по которой присоединяется загрузчик; TEXT-ключ везётся как `TEXT`,
  неотображаемый отвергается с именем), `PRIMARY KEY (a, b)` над обеими и два
  `FOREIGN KEY` с `ON DELETE CASCADE` — у строки связи нет собственной жизни.
  Предложения `ON UPDATE` нет и генерируемого ключа нет: пара назначается рукой.
  На таблицу-владельца ссылается первый внешний ключ: передайте имя, которое несёт
  собственный `CREATE TABLE` сущности, третьим аргументом
  (`LinkTableDef(OwnerClass, 'Tags', 'persons')`) — пустое имя разрешается через
  реестр класс-в-таблицу (`RegisterEntityTable`), как делает всякая загрузка связи;
  схема, построенная ни под именем реестра, ни под fallback-именем класса, обязана
  передать имя, иначе внешний ключ укажет на fallback и назначенный ключ упадёт на
  первой же строке.

Сам def сущности внешних ключей не несёт — собственные класса вливаются
присвоением, и рендеры компонуются. Из `tests/test_ddl.pas`:

```pascal
var
  tbl: TFkPersonTable;
  Def: TdTableDef;
begin
  tbl := TFkPersonTable.Create;
  try
    TFkPersonDdl.MakeTableDef(tbl, Def);
    Def.ForeignKeys := TdMetadataRegistry.EntityForeignKeys(TFkPerson);
    // CREATE TABLE fkperson (id INTEGER PRIMARY KEY, name TEXT NOT NULL,
    //   tagid INTEGER NOT NULL, code TEXT NOT NULL,
    //   FOREIGN KEY (tagid) REFERENCES fk_tags (id))
    Sql := TdCreateTableSql.Render(Def, dialectSQLite, False, '');
```

```pascal
  Def := TdMetadataRegistry.LinkTableDef(TFkPerson, 'Tags');
  // CREATE TABLE fkperson_tags (person_id INTEGER NOT NULL,
  //   tag_id INTEGER NOT NULL, PRIMARY KEY (person_id, tag_id),
  //   FOREIGN KEY (person_id) REFERENCES fkperson (id) ON DELETE CASCADE,
  //   FOREIGN KEY (tag_id) REFERENCES fk_tags (id) ON DELETE CASCADE)
  Sql := TdCreateTableSql.Render(Def, dialectSQLite, False, '');
```

Имена таблиц и ссылочные таблицы доходят до стейтмента без кавычек — простые
идентификаторы, иначе отказ с именем — а `AFieldQuote` закавычивает имена колонок и
списки, как везде. SQLite не навязывает внешние ключи, пока соединение не попросит:
`PRAGMA foreign_keys=ON` — явное решение вызывающего, библиотека не меняет состояние
соединения молча — и внутри транзакции прагма — no-op, поэтому SQLite3-соединение
принимает её как параметр подключения (`foreign_keys=ON`), который `demos/ddl_diff`
ставит перед `Connect` и затем показывает и отказанную строку связи, и каскад.

### Diff схемы

`EnsureSchema` сравнивает defs с существующей схемой и исполняет недостающее —
точка входа — сам мигратор, которому принадлежат соединение, запрос и дисциплина
стейтментов. Defs приходят из билдера и разрешителей раздела выше. Из
`demos/ddl_diff`:

```pascal
  SetLength(Defs, 3);
  // the person table with its own foreign keys merged in
  TPersonDdl.MakeTableDef(ptbl, Defs[0]);
  Defs[0].ForeignKeys := TdMetadataRegistry.EntityForeignKeys(TPerson);
  TTagDdl.MakeTableDef(ttbl, Defs[1]);
  // the mapping table of the BelongsToMany relation - the owner table
  // named explicitly, the same name the def above carries
  Defs[2] := TdMetadataRegistry.LinkTableDef(TPerson, 'Tags', ptbl.Name);
  Plan := mig.PlanSchema(Defs);
  for I := 0 to Pred(Plan.Count) do
    WriteLn('  ', Plan[I]);
  mig.EnsureSchema(Defs);
```

- Весь план проверяется до исполнения первого стейтмента (дисциплина
  `MigrateDown`): сперва рендерятся defs — не-простое имя таблицы, пустой список
  колонок или неотображаемая колонка отказывают до всякого запуска — затем читается
  и сравнивается существующая схема, и только потом начинается исполнение. Плохой def
  в любом месте списка останавливает всё, хорошая таблица до него тоже не создаётся.
- Сравнивается наличие таблиц и колонок — имя и объявленный тип. Имена сравниваются
  без учёта регистра; объявленные типы равны, когда читаются одинаково обратно на
  действующем диалекте. Вне семейства дата/время решают классы аффинности, и
  канонические слова каталогов серверов классируются, как слова SQLite: `INTEGER`
  принимает `INT`, `TINYINT`, `BIGINT` базы (на серверах также `integer`, `bigint`),
  `TEXT` — её `varchar(100)` и `CLOB` (также `character varying` серверов), `REAL` —
  `DOUBLE` (также `double precision`); MySQL хранит колонку `BOOLEAN` как `TINYINT`
  и отвечает каталогом тем же, поэтому boolean из def читает tinyint обратно.
  Семейство дата/время едет вместе — `datetime` сходит за `timestamp` из def, и
  канонические слова серверов тоже (`timestamp without time zone` PostgreSQL,
  `timestamp` MySQL), тогда как колонка `NUMERIC` — нет, хотя её класс аффинности
  тот же (вид поля результирующего набора ключуется на само объявленное слово,
  `AsDateTime` на не-дате отказывается). Сознательно не сравниваются: `NOT NULL`/
  `PRIMARY KEY` и прочие ограничения (они не ALTER-ятся), и лишние колонки, которые
  база может нести сверх отображаемого сущностью.
- Отсутствующая таблица создаётся, без `IF NOT EXISTS` — отсутствие проверено.
  Отсутствующая колонка приходит как голый
  `ALTER TABLE <t> ADD COLUMN <name> <type>` — без `NOT NULL`, которое SQLite и
  PostgreSQL отказывают без умолчания на непустой таблице (MySQL подставил бы свои
  умолчания за спиной diff-а). Строки, записанные до diff-а, читают добавленную
  колонку как NULL: нулевые значения для обычных свойств, `HasValue=False` для
  nullable-обёрток. `tests/test_schema_diff.pas` закрепляет золотые CREATE и ALTER,
  NULL-чтения, отказ на несовпадении типов, приятие аффинности и идемпотентность
  через счётчик стейтментов — на настоящей in-memory SQLite и на двойнике каталога
  для серверных диалектов, без живого сервера.
- Колонка, стоящая под объявленным типом, который читается иначе, отказывает весь
  прогон с обоими объявлениями — diff не ALTER-ит тип колонки (SQLite не может,
  серверы не просятся), а тихий обход сломал бы отображение пути чтения:
  `Column "Rate" of table "diffperson" is declared "INTEGER" in the database but "REAL" in the definition: SQLite cannot alter a column type.`
  Серверные диалекты отвечают той же формой и своими словами:
  `... is declared "INTEGER" in the database but "DOUBLE PRECISION" in the definition: the diff does not alter column types.`
- Defs сравниваются с базой, не сами с собой: два def одной таблицы в одном списке
  планируют два `CREATE TABLE`, и второй падает при исполнении. Передавайте каждую
  таблицу однажды.
- Каждый стейтмент идёт через `ExecuteDdl` со своей транзакцией: упавший
  останавливает прогон, стейтменты до него остаются применёнными.
- Чтения схемы — SELECT-ы на каждом диалекте: SQLite идёт через `PRAGMA table_info`,
  PostgreSQL и MySQL — через `information_schema.columns`, привязанный к
  `:table_name` и действующей базе (`current_schema()` / `DATABASE()`, та же
  привязка, что у поиска таблицы версий — каталог отвечает типом так, как сервер его
  канонизирует: `integer`, `double precision`, `timestamp without time zone`,
  `tinyint`). Поиск наличия на серверах фильтруется до `BASE TABLE`, поэтому
  одноимённое представление или одноимённая таблица другой схемы не отвечают ничего.
- Чтение схемы — SELECT на каждом диалекте, поэтому `PlanSchema` и актуальный
  `EnsureSchema` не исполняют ни одного стейтмента — вызов идемпотентен, и второй
  diff неизменённой схемы не исполняет ничего.
- `PlanSchema(ATables)` отвечает тем же стейтментами без исполнения — `TStringList`,
  который освобождает вызывающий; для ревью и логов.

### Версионированные миграции

`TdSQLdbMigrator` (или дженерик `TdGMigrator` над любой парой брокеров) держит
таблицу версий — `schema_version` по умолчанию, имя настраивается через
`VersionTableName` (простой идентификатор: буквы, цифры и подчёркивания, цифра не
первая, приводится к нижнему регистру; всё прочее, включая пустое имя, отказывается
через `EdMigrator`; мигратор закавычивает имя в своём SQL по-диалектному — двойные
кавычки, бэктики MySQL — поэтому зарезервированное слово — валидное имя), колонки
фиксированы (`version INTEGER PRIMARY KEY, name TEXT NOT NULL` на SQLite и
PostgreSQL, `version INT PRIMARY KEY` на MySQL — версии вставляются явно, без
генерируемого ключа) — и применяет то, что таблица ещё не перечислила. Наличие
таблицы ищется тоже по диалектам: `sqlite_master` дома, `information_schema.tables`
на серверах — привязанные к действующей базе (`current_schema()` на PostgreSQL,
`DATABASE()` на MySQL) и к настоящим таблицам, поэтому одноимённая таблица другой
схемы или представление не отвечают ничего (`tests/test_migrator.pas` закрепляет
SQL и DDL всех трёх, и `MigrateUp` над двойником брокера PostgreSQL). Из `demos/ddl`:

```pascal
  mig := TdSQLdbMigrator.Create(con);
  up1 := TStringList.Create;
  up1.Add('create table setting (id integer primary key, ' +
    'code text not null, value text not null)');
  down1 := TStringList.Create;
  down1.Add('drop table setting');
  mig.RegisterMigration(1, 'create setting', up1, down1);
  mig.MigrateUp;
```

- Списки операторов копируются при регистрации и остаются собственными мигратора:
  никто не выдаёт копии наружу, поэтому вызывающий может менять или освобождать
  свои объекты потом. Пустые строки в них — читаемость, а не операторы: в базу они
  никогда не отправляются. Up-список без оператора — миграция-маркер: она записывает
  свою версию и не исполняет ничего. Down-список без оператора не может отменить
  ничего, и `MigrateDown` отказывает ему, как отсутствующему.
- `MigrateUp` применяет отложенные миграции по возрастанию номеров — порядок
  регистрации не важен, промежутки между номерами дозволены, повторная регистрация
  одного номера отказывается. Номера начинаются с 1: 0 — базовая версия, та, что без
  миграций, и `RegisterMigration` отказывает номер ниже 1. Порядок — по номеру, не по
  времени: номер, зарегистрированный ниже уже применённого (2 после {1, 3}), идёт на
  следующем `MigrateUp`. Применённые версии, за которые не отвечает ни одна
  зарегистрированная миграция, оставляются в покое — их отказывает только
  `MigrateDown`.
- Каждая миграция идёт в собственной транзакции: операторы, затем строка версии,
  один COMMIT. Упавшая миграция откатывается одна — таблица, созданная ранним
  оператором той же миграции, уходит с ней — и поднимает
  `Migration <n> "<name>" failed: <reason>`; младшие остаются применёнными, и после
  исправления `MigrateUp` применит исправленную миграцию и остальные.
- `MigrateDown(AToVersion)` отменяет применённые миграции выше `AToVersion`, по
  убыванию, через их down-операторы и транзакции. Весь диапазон проверяется до
  первого down-оператора: миграция без down-операторов
  (`Migration <n> "<name>" has no down operators to undo it.`) или применённая
  версия, за которую ничего не зарегистрировано
  (`Applied migration <n> is not registered.`), отказываются со своими номером и
  именем, и ничего не отменяется — спуск никогда не останавливается на полпути.
  Отрицательная цель отказывается, 0 — база. Цель на или выше новейшей применённой
  версии не отменяет ничего, и база без таблицы версий тоже — она остаётся как есть,
  никакая таблица для no-op не создаётся.
- Ошибки сохраняют свои типы: упавшая миграция поднимает `EdMigrator` с номером и
  именем, упавший `ExecuteDdl` пропускает исключение драйвера насквозь как есть.
  Откат, который падает сам, никогда не прячет исходную ошибку: причина ведёт, а
  сбой отката сообщается рядом с ней.
- `MigrateUp` над актуальной схемой не исполняет ни одного стейтмента: поиск
  версии — SELECT (счётный тест в `tests/test_migrator.pas` гоняет второй вызов
  против счётчика стейтментов).
- Транзакционные правила соединения действуют без изменений: вызов внутри явной
  транзакции отказывается — каждая миграция обязана владеть своей транзакцией,
  откат не смог бы держаться только упавшей —, неявная транзакция, оставленная
  открытой чтением, усыновляется и коммитится с работой миграции.
- `ExecuteDdl(ASql)` исполняет один стейтмент под той же дисциплиной; этим путём
  идёт `CREATE TABLE` выше. Пустой стейтмент отказывается до касания базы.

### Чего этого нет

- Ни один живой сервер PostgreSQL/MySQL не задействован нигде в разделе DDL —
  диалектное поведение (миграции и diff схемы) закреплено золотыми строками и
  двойниками брокера; серверные прогоны diff-а идут через двойника каталога,
  отвечающего на чтения схемы, как отвечает `information_schema`.
- Diff схемы — аддитивный и идемпотентный: ни индексов, ни дрейфов `NOT NULL`/
  `PRIMARY KEY` существующих таблиц, ни прочих ограничений не сравнивается и не
  генерируется; разрушительные `ALTER`, переименования колонок и миграция данных
  не делаются — запишите их в миграцию руками.
- Внешние ключи приходят только из собственных объявлений `BelongsTo` класса и
  таблиц-связей `BelongsToMany`: `HasMany` без встречного `BelongsTo` на цели не
  генерирует внешнего ключа, и сторона цели таблицы-связи всегда `id`. Индексы не
  генерируются.
- Одновременные миграции нескольких процессов не поддерживаются.
- Операторы миграций не несут параметров, и имена версий едут через драйвер сырыми
  строками — держите их ASCII.

## Собственные брокеры

dOPF доходит до базы через два брокерских объекта, поэтому любой слой, умеющий вести
`TDataSet`, умеет вести и ядро — ядро (`dOpf` и соседние юниты в `core/`) пользуется
юнитом `DB` и не знает SQLdb:

- `TdConnectionBroker` — адаптер соединения: `Connect`/`Disconnect`,
  `StartTransaction`/`Commit`/`Rollback`/`InTransaction` и published-свойства
  `Driver`/`Database`/`User`/..., которые пробрасывает наследник `TdGConnection`.
- `TdQueryBroker` — адаптер датасета: `SQL`/`Params`/`Fields`, навигация,
  `Open`/`Execute`/`Post`/`Apply` и друзья.

Строгий транзакционный страж и счётчик `TransactionsEnded` живут в дженерик-ядре
(`TdGQuery` и `TdGConnection`), а не в брокере.

Оба базовых класса абстрактны по конвенции, а не по ключевому слову: каждый
виртуальный метод поднимает `EdNotImplemented`, кроме конструктора и двух членов
брокера запроса, несущих настоящий умолчальный результат — `GetLastInsertId`
(не сообщает генерируемого ключа) и `LimitClause` (стандартный
`LIMIT n OFFSET m`). Член, который адаптер оставил как есть, падает на первом
вызове, поэтому работающий адаптер переопределяет всё, чего касаются его пути.
Для обычного OPF — `Add`/`Modify`/`Remove`, `Get`/`Find`/`List`, `Apply` под
строгим умолчанием — это:

- брокер соединения: `GetConnection` (запрос принимает эстафету, когда создаётся с
  соединением, каков и внутренний запрос OPF, поэтому OPF нельзя даже построить над
  соединением, чей брокер его опустил), `StartTransaction`, `Commit`, `Rollback` и
  `InTransaction` (запрашиваются `StartTransaction` и транзакционными проверками
  запроса, поэтому строгий умолчальный режим нуждается в нём — только пассивный
  взгляд на транзакцию вокруг стейтмента терпит его отсутствие и с тех пор не
  считает ничего); плюс всё, что приложение само вызывает на соединении:
  `Connect`/`Disconnect` и каждое свойство настроек, которое оно ставит или читает
  (`Driver`, `Database`, ... — по геттеру и сеттеру на каждое);
- брокер запроса: `SetConnection` (эстафета выше), `SQL`, `Params` и `Close`
  (каждый стейтмент — `SetSql` сначала закрывает запрос), `UseUtf8` (когда бы
  сущность ни отображалась в стейтмент или из него), `Execute` (записи), `Open`,
  `Count`, `First`, `EOF`, `Next` и `Fields` (чтения), и `Apply` — или `Commit`,
  `Rollback`, `Undo` для одноимённых методов OPF.

Договор закреплён `TTestDOpf` в `tests/test_dopf.pas`, чьи `TMyConnBroker` и
`TMyQueryBroker` — минимальный рукописный адаптер (транзакционные вызовы,
`GetConnection`/`SetConnection` и `Apply` — ничего больше; тесты областей добавляют
собственный счётный `Post` поверх).

`brokers/dsqldbbroker.pas` — проработанный пример над SQLdb из fcl-db:
`TdSQLdbConnectionBroker` и `TdSQLdbQueryBroker` наследуют два брокера,
`TdSQLdbConnector = specialize TdGConnection<TdSQLdbConnectionBroker, TdLogger>` и
`TdSQLdbQuery = specialize TdGQuery<TdSQLdbQueryBroker, TdSQLdbConnector>` вплетают
их в дженерик-ядро, и алиасы `TdGSQLdbOpf` / `TdGSQLdbEntityOpf` /
`TdGSQLdbSessionOpf` специализируют дженерики OPF ядра этой парой. Собственный
брокер следует тому же рецепту; берите SQLdb-брокер как ориентир всего, что
переопределяет полный адаптер, от переключателя `UseUtf8` через `LastInsertIdSql`
до отказа критериальной пагинации.

## Сравнение

Когда dOPF, а когда что-то другое:

- **Голый SQLdb (`TSQLConnection` / `TSQLQuery`):** dOPF построен на нём и возвращает
  те же объекты датасетов — соединение и запрос остаются досягаемыми, и стейтмент,
  который критерий-API не выразит, уходит в явные перегрузки `Search`/`List`.
  Оставайтесь на голом SQLdb, если хотите каждый стейтмент рукописным и вообще без
  отображения; берите dOPF, если хотите сущности, сессии с identity map, связи,
  типизированные критерии и миграции — без самописной обвязки этого всего.
- **tiOPF:** более старый, перегруженный паттернами OPF (медиаторы, визитёры, свой
  GUI-ярус) — фреймворк, который усыновляется целиком. dOPF нарочно меньше:
  published-свойства, дженерики и два брокерских объекта, ничего сверх юнитов fcl-db.
- **mORMot (2):** куда больший интегрированный фреймворк — REST/SOA-сервер, ORM,
  аутентификация, логирование, внедрение зависимостей. Его ORM нацелен на его
  собственный стек, и для тяжёлых клиент-серверных и REST-сервисов он сильнее.
  dOPF — тощий слой персистентности для приложения Lazarus/FPC, которое уже сидит на
  датасетах SQLdb и хочет объектного отображения, связей и миграций; устанавливается
  из OPM без зависимостей сверх fcl-db.

Честная граница самого dOPF: малые и средние приложения, один разработчик или
небольшая команда, базы, досягаемые через SQLdb — разделы выше говорят, чего он
не делает.

## FAQ

- **Колонка, названная как зарезервированное слово, ломает сгенерированный SQL.**
  Собственные стейтменты OPF — select из `Get`/`Find`/`List`, insert, update, delete —
  и рендер критериев закавычивают каждое имя поля через `FieldQuote` (по умолчанию
  пустой); поставьте `Opf.FieldQuote := '"'` (или `` ` `` для MySQL) — смена
  перестраивает закэшированные стейтменты OPF. Имена таблиц никогда не
  закавычиваются — поэтому выглядящее простым зарезервированное слово проходит
  проверку идентификатора и всё равно ломает стейтмент: таблица `order` никем не
  отвергается, `CREATE TABLE` (и каждый `SELECT` после него) падает на сервере.
  Выберите другое имя. Загрузчики связей — ленивый, пакетный и опережающий — строят
  SQL без `FieldQuote`: зарезервированное слово в таблице или ключевой колонке связи
  им тоже не помогает.
- **Запись поднимает `EdQuery` о недостающей транзакции.** Строгие транзакции —
  умолчание с 4.0 — откройте явную через `StartTransaction` или `RunInTransaction`
  (см. Transactions).
- **`Apply` сессии говорит «нечего коммитить».** `Apply` сессии — это `Flush` +
  `Commit`, и он отказывает, когда после flush не активна ни одна транзакция —
  ничего не было в очереди и ни одна не открыта — вместо молчаливого бездействия.
  Откройте единицу работы `StartTransaction` до записей или вызовите один `Flush`.
- **`Apply` внутри области `RunInTransaction` закрывает транзакцию области раньше.**
  Каждый `Apply` — запроса, OPF, сессии (`Flush` + `Commit`) — коммитит транзакцию,
  в которой идёт, включая область: явная единица окончена, и под строгим умолчанием
  следующая запись того же колбэка поднимает `EdQuery`. Сама область не падает на
  закрывающем коммите — у SQLdb-брокера коммит без активной транзакции ничего не
  делает — но область больше не атомарна: сбой после `Apply` откатывает лишь то,
  что шло после, а закоммиченное `Apply`-ем остаётся закоммиченным. Коммитьте в
  одном месте: либо пусть колбэк только записывает (сессия вызывает `Flush`, не
  `Apply`), и коммитит область, либо коммитьте через `Apply` вне области.
- **Поиск, который критерий-API не выразит.** Держите явный SQL в перегрузках
  `Search`/`List`, которые его принимают — `Find` принимает только критерии.
- **Чтение всех строк не требует объекта критерия.** Передайте nil туда, где стоит
  критерий — `Find(entity, nil)`, `Find(entity, list, nil)`, `List(list, nil)` —
  полная выборка, тот же голый стейтмент, который рендерит пустой `TdCriteria`
  (без WHERE, без ORDER BY, без LIMIT); объект не обязан создаваться лишь чтобы
  выразить «без фильтра».
- **`EnsureSchema` отказывает моей существующей базе из-за объявленного типа.**
  Diff сравнивает объявленные типы так, как они читаются обратно на действующем
  диалекте: классы аффинности совпадают (`INTEGER` принимает `INT`/`TINYINT`/`BIGINT`
  и `integer`/`bigint` серверов, `TEXT` принимает `varchar(100)`/`CLOB` и
  `character varying` серверов, `REAL` принимает `DOUBLE`/`FLOAT` и
  `double precision` серверов), а слова дата/время едут вместе — на серверах под
  каноническими написаниями каталога (`timestamp without time zone` на PostgreSQL;
  MySQL отвечает на свои колонки `BOOLEAN` как `tinyint`). Отказывает колонка,
  чей класс различен (def `INTEGER` над колонкой `TEXT`, колонка `NUMERIC`/`DECIMAL`
  под def `timestamp`) — diff не ALTER-ит тип колонки, поэтому пересоздайте таблицу
  с типами колонок, которые несёт def (или запишите ALTER руками как миграцию).
