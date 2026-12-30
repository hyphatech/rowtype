# Changes

## 0.12.1 (2026-12-30)

- `rowtype-migrate create --if-missing` leaves a database that is there as it
  is and succeeds, on Postgres and on SQLite, so a script that readies one may
  run again. `Rowtype_migrate_postgres.create` and
  `Rowtype_migrate_sqlite.create` take `?if_missing`.

## 0.12.0 (2026-12-15)

- `Rowtype.reason` is the ways a connection fails and nothing else: `` `Request ``
  and `` `Too_large `` are gone from it, which no statement ever answered. A
  match that named them drops the two cases.
- `rowtype-postgres` takes postgres-eio 0.7.

## 0.11.0 (2026-12-15)

- `` `Lost `` and `` `Unsent `` carry a reason beside their words, `` `Lost
  (`Timeout, m) ``, where they carried the words alone: `Rowtype.reason` says
  whether a name had no address, nothing took the connection, the
  certificate was not trusted, TLS failed, a limit passed, the connection
  closed or the server broke its protocol. A dialect's
  `transaction_failure` carries the same, and so does every library of
  Hypha Stack.
- `rowtype-postgres` takes postgres-eio 0.6.

## 0.10.4 (2026-12-03)

- Every package installs the documentation for agents, `llms.txt` and every
  page, in `$(opam var <package>:doc)`, and every interface it installs
  names its page there, or `llms.txt`. The README's *With an agent* says so.
- The reference's table of packages names `rowtype-test`.

## 0.10.3 (2026-11-22)

- The rowtype package installs its documentation for agents: each page as
  Markdown and `llms.txt`, at `$(opam var rowtype:doc)`. The README's *With an
  agent* gives the line for a project's `AGENTS.md` that sends an agent there.

## 0.10.2 (2026-11-10)

- rowtype is published to open-opam, `opam repo add open-opam
  https://github.com/open-opam/opam-repository.git`, and no longer to Hypha's
  opam repository.

## 0.10.1 (2026-11-08)

- `rowtype-test` names its databases at random, and `rowtype-migrate`'s dump
  its scratch database: runs in containers of their own, where every process
  may have the same id, share a server handed to them, where two at once, or
  one after a killed one, were refused a name already taken.

## 0.10.0 (2026-11-02)

- `Rowtype_sqlite.Transaction.within` no longer commits the work of a fiber
  cancelled while its last statement ran: the statement still answers, and
  the transaction now rolls back and the cancellation passes, as its
  documentation says.
- `rowtype-test` installs without its tests: its command links
  `eio_main`, which the package asked for only with them.
- `Rowtype_test.database` drops a case's copy when the case's fiber is
  cancelled, and lets the cancellation pass as itself, where the copy stayed
  and the cancellation came out as `Fun.Finally_raised`.
- `rowtype-test` says what its cleanup could not remove: a case's database
  that could not be dropped is `Rowtype_test.database`'s `Error`, and a
  container, a template, or the database of a case that raised is a
  warning on the `Logs` source `rowtype-test`, which `rowtype-test run`
  prints. Each was dropped without a word.
- Breaking: `Rowtype_test.template`'s `setup` fails with its own error, an
  open polymorphic variant merged with rowtype-test's, as
  `Rowtype_migrate_postgres.run`'s work does: a migration's error comes back
  as itself, where it had to be turned into a string. `` `Setup `` is gone,
  since the setup's own tags say what failed.
- `rowtype-test` starts Postgres in Docker as it does in Podman:
  ``Rowtype_test.server ~runtime:`Docker``, and `rowtype-test run --runtime
  docker`. Podman stays the default. Breaking: `` `Runtime `` and
  `Rowtype_test.container` carry the runtime with what they said before.
- A runtime that is not on `PATH` is named, with what to do, where its
  failure was empty.
- `rowtype-test run` hands on the container it started as
  `ROWTYPE_TEST_CONTAINER`, in `Rowtype_test.container_to_string`'s words,
  and `Rowtype_test.server ~url ~container` takes it back, so a suite run
  under it can run `pg_dump` of the server's version there.
- `rowtype-test run` exits as a shell does when its command is killed by a
  signal, 143 for `SIGTERM`, where it gave OCaml's number and so another
  signal's status; and it hands on `TEST_DATABASE_URL` as it was handed.

## 0.9.1 (2026-11-01)

- `rowtype-test`, Postgres for a test run as a pytest session fixture
  gives it: `rowtype-test run -- COMMAND` starts one server in Podman,
  hands it to every suite the command runs as `TEST_DATABASE_URL`, and
  removes it when the command ends, whatever its result.
  `Rowtype_test.template` runs a suite's migrations once into a template,
  and `Rowtype_test.database` gives each case a copy of it, dropped after.
  A suite run alone starts and removes a server of its own, and a
  container a killed run left is removed by the next.

## 0.9.0 (2026-10-21)

- `rowtype-sqlite`, a backend for SQLite: the same statements and shapes,
  run on a database file or one in memory through the `sqlite3` binding,
  each statement on a system thread so the domain's other fibers go on.
  Every scalar is kept as one of SQLite's kinds of value -- an instant as
  UTC text `datetime()` reads, an array as a JSON array `json_each` reads --
  and a placeholder is `$1` or SQLite's `?1`. `Rowtype_sqlite.Transaction`
  begins deferred, immediate or exclusive, rolls back a `COMMIT` SQLite
  refused, and tells a savepoint released from one whose transaction a
  script ended. It is the one package of rowtype that binds C, since SQLite has
  no protocol to speak in OCaml. `Rowtype_sqlite.Pool` lends connections
  to one file, `Rowtype_sqlite.verify` checks statements against the
  database without running them, and `Rowtype_sqlite.copy_in` loads rows
  from a `Seq.t`, as their Postgres namesakes do.
- `rowtype-migrate` migrates SQLite as it does Postgres: the same files,
  record and refusals, and the command takes `--url sqlite:PATH`. A SQLite
  dump and squash need no server and no `pg_dump`.
- Breaking: a database's migrations are its dialect's library.
  `Rowtype_migrate` keeps the files, the record and its rules, and exports
  them for a dialect: `Dialect`, `Make` over it, `status`'s record and
  `refusal`. Postgres's `run`, `create`, `drop`, `apply`, `status`, `dump`,
  `squash` and `default_lock` are `Rowtype_migrate_postgres`'s, in the
  library `rowtype-migrate.postgres`, with the signatures they had, and
  SQLite's are `Rowtype_migrate_sqlite`'s, in `rowtype-migrate.sqlite`.
  `Rowtype_migrate.squash` remains, under its name with another signature:
  the proof of a baseline over a dialect's `~dumped`, which connects to
  nothing. Each dialect is built where its backend is installed, so a
  program and the command link the dialects it uses and no other, and
  installing `rowtype-migrate` alone no longer brings Postgres. `dump`'s and `squash`'s `~pg_dump` and
  `~restrict_key` are optional, with the command's defaults. A `status`'s
  `edited`, `late` and `behind` hold the migrations, not their versions, and
  `Rowtype_migrate.refusal` says the disagreement `apply` refuses a source
  for, which `rowtype-migrate status` now prints in `up`'s words.
  `Rowtype_migrate.Dialect.exclusively` and `Make.apply` take no lock,
  which is Postgres's dialect's own, and `Rowtype_migrate_postgres.dump`
  and `squash` lose `?lock`, which a scratch database no other process
  sees never needed. The command refuses `--lock`, `--pg-dump` and
  `--restrict-key` for a `sqlite:` URL rather than ignoring them, and
  `dump` and `squash` take no `--lock`.

- A database that ran a migration named `baseline` is no longer refused
  as edited once a squash replaces it: whether the baseline ran at its
  version is told by what the database recorded below it, not by the name.
  A squash through the only migration, named `baseline`, is refused, since
  a database that ran it could not be told from one the baseline made.

- A Postgres `dump` or `squash` whose scratch database could not be
  dropped says so, an error on `rowtype-migrate.postgres` naming the
  database to drop by hand, where it said nothing; the command prints its
  libraries' warnings and errors.

## 0.8.1 (2026-10-16)

- Installs from Hypha's opam repository:
  `opam repo add hypha https://github.com/hyphatech/opam-repository.git`,
  then `opam install rowtype rowtype-postgres rowtype-migrate`. The
  `pin-depends` are gone: rowtype-postgres takes postgres-eio 0.5, up to
  its next breaking release.

## 0.8.0 (2026-10-14)

- Breaking: `Rowtype_migrate.create`, `drop`, `dump` and `squash` take the
  capabilities they use -- `~sw`, `~net`, `~mono_clock`, and `~process_mgr`
  for the two that run `pg_dump` -- where 0.7.0 had them take Eio's
  environment, as Eio has a library take what it uses and a program alone
  hand over its environment. Their connections live on `sw`.
  `Rowtype_migrate.run env target f`, the bracket a program opens, still
  takes the environment.

## 0.7.0 (2026-10-14)

- Breaking: `rowtype-postgres` needs postgres-eio 0.5.0. `Pg.Listener.connect`'s
  `?heartbeat` is `?keep_alive`, the word the driver uses. The driver now
  sets `DateStyle`, `IntervalStyle`, `client_encoding` and
  `extra_float_digits` on every connection itself, so `Pg.connect`,
  `Pg.Pool.create` and `Pg.Listener.connect` refuse, as `` `Db ``, a
  parameter giving one of them another value, where the two styles were
  silently overridden; the other two were not set at all, so text in a
  database whose encoding is not UTF-8 was misread, and a float read in
  text from a server set to `extra_float_digits=0` came back rounded.
- A statement whose fiber is cancelled is cancelled at the server once:
  the driver asks, and the second request this library sent on top of it
  is gone.
- Breaking: a connection target is a `Pg.Conninfo.t` everywhere, and is
  read by `Pg.Conninfo.of_string` alone. `Rowtype_postgres.conninfo`, a
  second reading of a connection string, and `on_database`, which wrote
  one naming another database, are gone: `Pg.Conninfo.of_string` and
  `Pg.Conninfo.with_database` do both. `Rowtype_migrate`'s `run`,
  `create`, `drop`, `dump` and `squash` take a `Pg.Conninfo.t` where they
  took a URL, which the command reads once.
- `Rowtype_migrate.apply` stops with the new `` `Lock `Lost `` where its
  connection was lost between two migrations, where it went on applying
  them on a connection made again that no longer held the advisory lock,
  beside any other process migrating, and answered `Ok`.
- Breaking: a database made from a baseline holds the baseline to its
  text, as any migration: an edited baseline is refused as
  `` `Record (`Edited _) `` where it was accepted, its version taken for
  history. A database that recorded the migration the baseline replaced
  still compares nothing up to it.
- `Rowtype_migrate.run`, and so every command, bounds the connect and
  nothing after it, as it says: a statement ran into the driver's 30 s
  bound on every read, so a `create database` that took longer, or any
  statement outside `apply`, which lifts it, was cut off.
- Breaking: one word for one thing across the libraries.
  `Rowtype_migrate.run`, which applies migrations, is
  `Rowtype_migrate.apply`, and `run` is the bracket that was
  `with_connection`, as spindle's `run` is: `run env target f` makes a
  connection on a switch of its own, the network and the monotonic clock
  taken from `env`, and closes it when `f` returns. `create`, `drop`,
  `dump` and `squash` take `env` the same way, where they took `~sw`,
  `~net`, `~mono_clock` and `~process_mgr`, and own the switch their
  connections live on: `Rowtype_migrate.dump env ~pg_dump ~restrict_key
  ~migrations target`.
- Breaking: `Rowtype_postgres.error` names every failure the backend
  answers -- a statement's, `verify`'s `` `Disagreements ``, a pool's
  and a transaction's own -- and `Rowtype_postgres.error_to_string` tells
  all of them, so a transaction in a borrowed connection, joined into one
  result, is told in one call. `Pg.Pool.error_to_string` and
  `Pg.Transaction.error_to_string`, which each told a part, are gone.
- Breaking: a shape over a type of your own is spelt as wiretype spells
  one: `S.conv ty ~of_ ~to_` is `S.map ty ~parse ~print`, and
  `S.parse ty ~of_ ~to_` is `S.parse ty ~parse ~print`, whose `~parse`
  answers `(_, string) result` where it answered an option. A value it
  refuses is the row's `` `Db `` error naming the column, followed by
  `~parse`'s sentence, where it said only "unreadable value".
- Breaking: `Rowtype.error` gains `` `Unsent of string ``, the word every
  Hypha library uses for work that never went out, so trying again is
  safe. A connection that could not be made -- by `Pg.connect`,
  `Pg.Pool.create`, `Pg.Listener.connect`, or `Pg.revive` and the revival
  `Pg.Transaction.within` makes before it begins -- because nothing
  answered is `` `Unsent ``, where it was `` `Db ``, and
  `Pg.Transaction.failure` gains it, where `within` answered
  `` `Not_committed ``. A server that refused the connection is still
  `` `Db ``, and `within` on it `` `Not_committed ``.
- A listener's `listen`, `unlisten` or `next` sent with no answer back --
  a timeout, a broken socket -- is `` `Lost ``, as a statement's is, where
  it was `` `Db ``.

## 0.6.0 (2026-10-13)

- Breaking: `rowtype-postgres` needs postgres-eio 0.4.0, whose
  `Conninfo.t`, which `Rowtype_postgres.Conninfo` is, is a private
  record: `{ c with database = name }` is
  `Rowtype_postgres.Conninfo.with_database c name`, and
  `{ c with connect_timeout = Some span }` is
  `Rowtype_postgres.Conninfo.with_connect_timeout c span`.
- Breaking: a unique, exclusion or foreign-key constraint declared
  `DEFERRABLE` that refuses a write at `COMMIT` makes
  `Pg.Transaction.within` answer `` `Conflict `` with the constraint's
  name, as the same violation found by a statement does, where it
  answered `` `Not_committed ``. `Pg.Transaction.failure` gains
  `` `Conflict ``, so a match on what `within` answers handles it.
- What a migration sets for its session -- a `set search_path`, a
  `set lock_timeout` -- ends with it: `up` resets the session after every
  migration, not only after a baseline, so a schema no longer depends on
  which migrations were applied together in one run.
- Breaking: `Rowtype_migrate.error` groups the four ways the database's
  record disagrees with the files under one tag, `` `Record `` --
  `` `Record (`Behind m) ``, `` `Record (`Unknown v) ``,
  `` `Record (`Edited m) ``, `` `Record (`Late m) `` -- so a caller handles
  them in one arm; `` `Failed `` is `` `Migration_failed ``, and
  `` `Invalid `` is `` `Invalid_argument ``, words no other library's
  failure is likely to share once the variants are merged.

## 0.5.0 (2026-10-12)

- A library's migrations are a history of their own: a library ships them
  in its package, `rowtype-migrate --source <package>` (or
  `--source <name>=<dir>`) applies them before the application's, and each
  source is ordered and checked only among its own, so a library's
  migration is never late beside an application's. `Rowtype_migrate.run`,
  `dump` and `squash` take `?libraries`; `source` and `of_package` make
  one; `squash` leaves a library's tables out of an application's
  baseline.
- Breaking: the record's table gains a `source` column, and its key is the
  source and the version. A record made before is given them on its next
  `up`, every row the application's, `app`; nothing else is asked of it.
- Breaking: `Rowtype_migrate.status` answers a status for each source, the
  application's last, and `status` has a `source` field.
- `rowtype-migrate new` writes one line, asking what the migration changes
  and why; it no longer says in every file that a migration is forward only,
  which the command holds.

## 0.4.0 (2026-10-11)

- Breaking: `commit` leaves `Rowtype.Backend`. A backend runs its own
  transactions, since databases differ in how one begins and what a
  `COMMIT` after a failed statement does, and `Rowtype.Make` runs none.
  A backend that defines `commit` still compiles, the value now its own;
  code that calls `B.commit` through a `Rowtype.Backend`, in a functor
  over one, does not, and calls its backend's transaction instead.
- Breaking: in `rowtype-postgres`, every duration is an `Mtime.Span.t`
  named for what it bounds, not a float of seconds named for its unit, so
  a wait in the wrong unit no longer compiles. `connect`'s and
  `Listener.connect`'s `?timeout_s` is `?timeout`, `Listener.connect`'s
  `?heartbeat_s` is `?heartbeat`, `Pool.create`'s `?timeout_s`,
  `?wait_s`, `?max_lifetime_s` and `?idle_check_s` are `?timeout`,
  `?wait`, `?max_lifetime` and `?idle_check`, and `Pool.use`'s `?wait_s`
  is `?wait`: write `~timeout:Mtime.Span.(10 * s)`.
- Breaking: in `rowtype-postgres`, `timeout_s` is `timeout`, and
  `set_timeout_s conn t` is `set_timeout conn ~timeout:t`, with
  `t : Mtime.Span.t option`, as postgres-eio writes it.
- `rowtype-postgres` asks for postgres-eio 0.3.0, and pins it at that tag.
  Breaking: the `Conninfo.t` field `connect_timeout_s : float option`,
  which `Rowtype_postgres.Conninfo` re-exports, is
  `connect_timeout : Mtime.Span.t option`; a connection string still
  gives it in whole seconds.
- `rowtype-migrate` links `mtime`, for the ten seconds its commands give
  a connect.

## 0.3.0 (2026-10-11)

- In `rowtype-migrate`, a record's table refused for its name says the
  name starts with a letter or an underscore, as its odoc now does too:
  `1migrations`, all of whose characters were allowed, was refused with
  words that named only the characters.
- In `rowtype`, `Rowtype.error`'s `` `Closed `` is `` `Connection `Closed ``,
  the connection's state under the connection, so a program that merges
  it with a pool's error reads which one closed. Its words are unchanged.
  Breaking: a match over the error names `` `Connection `Closed ``.
- In `rowtype-postgres`, `Pool.error` is
  `` [ `Pool of [ `Busy | `Closed ] ] ``, the pool's states under the pool:
  `Pool.use` answers `` `Pool `Busy `` where it answered `` `Busy ``, and
  `` `Pool `Closed `` at once for a closed pool, where it waited out
  `wait_s` and answered `` `Busy ``, and `Pool.error_to_string` is
  postgres-eio's. Breaking: a match on what `Pool.use` answers names
  `` `Pool ``.
- In `rowtype-postgres`, every failure it answers has a printer beside it:
  `Transaction.error_to_string` for what `Transaction.within` answers, its
  own failures and a statement's, `Pool.error_to_string` for a
  `Pool.error`, and `error_to_string` for what `verify` answers,
  `` `Disagreements `` included. A statement's failure is told as `Rowtype.error_to_string`
  tells it.
- Breaking: OCaml 5.5 or later is required. The opam files asked for 5.4,
  which CI tested and nothing else did; every switch the code is written
  in is 5.5.
- The `rowtype-postgres` package pins postgres-eio to its 0.2.0 tag from its own opam
  file, so pinning rowtype is the whole install.
- `rowtype-postgres` asks for postgres-eio 0.2.0, and what changed there
  reaches it. Breaking: `Conninfo.protocol_minor`, which `Rowtype_postgres.Conninfo`
  re-exports, is gone; it was a step of the driver's start-up. Breaking: a
  fiber cancelled while `Pool.use` runs its function stops at once, its
  connection closed and made again at the next lend, where the function
  ran to its end; and a `Listener` whose server is restarting waits for it,
  where `next` answered the server's refusal.
- In `rowtype-postgres` and `rowtype-migrate`, a connection string whose
  password holds an unquoted space is refused without repeating the words
  after the space, which are the password's: `password=ab12 cd34` was
  refused naming `"cd34"`. The refusal says to quote the password.
- In `rowtype-postgres`, a fiber cancelled inside `Transaction.within`
  between statements -- at a sleep, a wait, anything but a statement in
  flight -- closes the connection, which ends the transaction, where it
  left the transaction open, with its locks, and the next `within` on it
  refused. The next `within` makes the connection again.
- In `rowtype-migrate`, a migration file that ends its own transaction -- a
  `commit` or a `rollback` in it -- is refused, and its record removed,
  where it was recorded as applied even when what followed its end failed.
  The refusal names the `-- rowtype-migrate: no transaction` directive.
  Breaking: such a file, which applied before, is now refused. A migration
  runs through `Transaction.within`, once.
- In `rowtype`, a row with more columns than its shape reads is refused, as
  one with fewer is and as `verify` refuses the statement, where the
  columns after the shape's were dropped: `select 1, 2` read as `S.int`
  answered 1. Breaking: such a read, a `find` of `S.unit` over a
  `select` included, is now refused; a statement whose rows are not read
  is an `exec`.
- In `rowtype-postgres`, a value its scalar cannot hold -- an `int8` past 63
  bits read as `S.int`, infinity, a year outside 1 to 9999 -- is refused
  as what it is, naming what reads it, `Rowtype.int64` or a NULL read
  with `Rowtype.opt`, where it was told as a type it is not ("expected
  INT, got a value of type 20").
- Breaking: `commit` leaves `Rowtype.S`, and so `Rowtype_postgres`, since a
  `begin` and a `commit` sent by hand lose what `Transaction.within` tells
  apart: a `COMMIT` that rolled back an aborted transaction. It stays in
  `Rowtype.Backend`. `exec_raw` is for DDL and a session's settings, and a
  transaction is `Transaction.within`'s.

## 0.2.0 (2026-10-06)

- `rowtype-postgres`: an array's element is read as its own type is, so
  a `real[]` holds the same floats a `real` does, and a `text[]` is
  refused as an array of `int`, `bool` or JSON as a `text` is. Breaking:
  a statement that read the wrong type through an array is now refused.
- `rowtype-postgres`: a read accepts exactly the types `verify` does, in
  binary and in text alike, where the driver alone read any type with no
  binary form as its text -- a `numeric` as an `int`, an enum as JSON --
  and `S.text` read a `bool`, an integer, or with no statement cache a
  `date`. An enum is read by `S.enum`, below, and any other type the
  database made through a cast, `::text`, which its refusal names.
  Breaking: such reads are refused, and an enum read as `S.text` needs
  `S.enum` or the cast.
- `rowtype`: `S.enum label values` reads and writes an enum through the
  labels of the program's own type, with no cast in the SQL, alone or in
  an array; a row holding a label none of `values` has is refused, naming
  its column. `rowtype-postgres`: `verify` holds such a column to an enum
  that has every one of the labels, and refuses a list of none or one that
  repeats a label; a label only the database has is no disagreement, so a
  migration may add one ahead of the code. Breaking for a backend:
  `Enum` joins `Rowtype.scalar`.
- `rowtype`: `` `Closed `` and `` `Lost `` join `Rowtype.error`. A
  statement on a closed connection is `` `Closed ``, sent nothing and did
  nothing; one whose connection failed in flight -- a timeout, a broken
  socket, a FATAL from the server -- is `` `Lost ``, and may have taken
  effect. Both were `` `Db ``. Breaking: a match over the error needs both.
- `rowtype-postgres`: a transaction whose `COMMIT` was lost in flight
  answers `` `Lost ``, which joins `Transaction.failure`, where it
  answered `` `Not_committed `` though the server may have committed.
  Breaking.
- `rowtype-postgres`: a fiber cancelled with a statement in flight on a
  connection of its own asks the server to cancel the statement, as a
  pooled connection already did, where the statement ran on to its end
  for nobody, holding its locks and committing what it wrote.
- `rowtype`: `run_many` runs an `exec` statement once for each value, in
  one round trip and all or nothing, and a backend's `batch` is what it
  runs on. Breaking for a backend: `batch` is required.
- `rowtype-postgres`: `Listener.unlisten` stops hearing a channel, and
  `Listener.connect` takes `?parameters`, as the driver's does.
- `rowtype-postgres`: the documentation says that a raise from `fold`'s
  function closes the connection.

## 0.1.0 (2026-10-06)

First release.

- `rowtype`: a query's parameters and rows described once, binding and
  decoding both, with every failure a polymorphic variant; integers to
  the whole of an `int8`, floats, text, bytes, bools, instants, dates and
  timestamps as `Ptime` values to the microsecond, intervals as their
  months, days and microseconds, uuids as `Uuidm.t`, JSON, options,
  arrays and your own types; `fold` over a result without holding it.
- `rowtype-postgres`: the Postgres backend over postgres-eio, with a pool,
  a listener, transactions with serializable retries and their own
  failures named as a type, statements checked against the database, and
  `copy_in`, a load of any size bound by a shape and streamed through one
  COPY.
- `rowtype-migrate`: plain SQL migrations, forward only, applied under an
  advisory lock and known by their digests, every refusal and failure a
  polymorphic variant naming its migration; a schema dump, and squashing
  into a baseline.
