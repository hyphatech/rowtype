module S = Rowtype
module Pg = Rowtype_postgres

let ok = function
  | Ok v -> v
  | Error e -> Alcotest.failf "unexpected error: %s" (S.error_to_string e)

(* The application's status, the last of the ones a status answers, one
   for each source. *)
let app_status ?table db migrations =
  Result.map
    (fun statuses ->
      match List.rev statuses with
      | st :: _ -> st
      | [] -> Alcotest.fail "a status answered no source")
    (Rowtype_migrate_postgres.status ?table db migrations)

let words = Rowtype_migrate.error_to_string
let span = Alcotest.testable Mtime.Span.pp Mtime.Span.equal

let ok_s = function
  | Ok v -> v
  | Error e -> Alcotest.failf "unexpected: %s" (words e)

(* A version from its fourteen digits, and back. *)
let version n =
  match Rowtype_migrate.version_of_int n with
  | Some v -> v
  | None -> Alcotest.failf "%d is not a version" n

let number (v : Rowtype_migrate.version) = (v :> int)
let numbers = List.map number
let names = List.map (fun (m : Rowtype_migrate.migration) -> number m.version)

(* Each case gets a database of its own. See [db_target.ml]. *)
let on_db suite setup f =
  Db_target.with_postgres suite (fun target ->
      let db = Db_target.connect suite target in
      Fun.protect
        ~finally:(fun () -> Pg.close db)
        (fun () ->
          List.iter (fun s -> ok (Pg.exec_raw db s)) setup;
          f db))

(* A connection bounded as a server bounds its own, so a migration has a
   bound to lift. Postgres reads the bound in whole milliseconds, so it is
   written rounded up. *)
let connect suite ?statement_timeout target =
  let parameters =
    match statement_timeout with
    | None -> []
    | Some bound ->
        let ns = Mtime.Span.to_uint64_ns bound in
        let ms = Int64.unsigned_div (Int64.add ns 999_999L) 1_000_000L in
        [ ("statement_timeout", Int64.to_string ms) ]
  in
  ok
    (Pg.connect ~sw:(Db_target.sw suite) ~net:(Db_target.net suite)
       ~mono_clock:(Db_target.mono suite) ~parameters target)

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    i + n <= h && (String.equal (String.sub haystack i n) needle || go (i + 1))
  in
  go 0

(* A migration is bounded by nothing but itself, whatever the connection
   carries for requests: the server's statement bound and the driver's on
   every read, each lifted for the run and each back after it. *)
let test_a_migration_is_unbounded suite () =
  Db_target.with_postgres suite (fun target ->
      let db = connect suite ~statement_timeout:Mtime.Span.(100 * ms) target in
      let reads = Some Mtime.Span.(200 * ms) in
      Pg.set_timeout db ~timeout:reads;
      Fun.protect
        ~finally:(fun () -> Pg.close db)
        (fun () ->
          (match
             Rowtype_migrate_postgres.apply db
               [
                 {
                   Rowtype_migrate.version = version 20260101000000;
                   name = "slow";
                   kind = Transaction;
                   sql = "select pg_sleep(0.3); create table slow (n int)";
                 };
               ]
           with
          | Ok () -> ()
          | Error m ->
              Alcotest.failf "the migration was cut short: %s" (words m));
          Alcotest.(check (option span))
            "the read bound back" reads (Pg.timeout db);
          Pg.set_timeout db ~timeout:None;
          match Pg.exec_raw db "select pg_sleep(1)" with
          | Error _ -> ()
          | Ok () -> Alcotest.fail "the request bound did not come back"))

(* What would run, read without running it -- and without writing so much
   as the table that records it, so a status is safe against production. *)
let test_a_status_says_what_is_pending_and_writes_nothing suite () =
  on_db suite [] (fun db ->
      let m v name =
        {
          Rowtype_migrate.version = version v;
          name;
          kind = Transaction;
          sql = "select 1";
        }
      in
      let first = m 20260101000000 "first"
      and second = m 20260102000000 "second" in
      let pending_of (st : Rowtype_migrate.status) =
        List.map (fun (m : Rowtype_migrate.migration) -> m.name) st.pending
      in
      let st = ok_s (app_status db [ second; first ]) in
      Alcotest.(check (list string))
        "all pending, in order" [ "first"; "second" ] (pending_of st);
      Alcotest.(check (option bool))
        "and nothing written" (Some false)
        (ok
           (Pg.run db
              (S.find_opt ~params:S.unit ~row:S.bool
                 "select to_regclass('schema_migrations') is not null")
              ()));
      ok_s (Rowtype_migrate_postgres.apply db [ first ]);
      let st = ok_s (app_status db [ first; second ]) in
      Alcotest.(check (list string)) "one left" [ "second" ] (pending_of st);
      Alcotest.(check (list (pair int string)))
        "one applied"
        [ (20260101000000, "first") ]
        (List.map (fun (v, n) -> (number v, n)) st.applied);
      let st = ok_s (app_status db [ second ]) in
      Alcotest.(check (list int))
        "a version this list does not know" [ 20260101000000 ]
        (numbers st.unknown);
      Alcotest.(check (option int))
        "and run refuses it" (Some 20260101000000)
        (match Rowtype_migrate_postgres.apply db [ second ] with
        | Error (`Record (`Unknown v)) -> Some (number v)
        | Ok () | Error _ -> None))

(* A migration is known by its text: one edited after it ran is refused,
   one merged after a later one ran is refused, and a database migrated
   before the digests were kept has them recorded on its next run. *)
let test_a_migration_is_held_to_what_ran suite () =
  on_db suite [] (fun db ->
      let m v name sql =
        { Rowtype_migrate.version = version v; name; kind = Transaction; sql }
      in
      let first = m 20260101000000 "first" "create table a (n int)"
      and third = m 20260103000000 "third" "create table c (n int)" in
      ok_s (Rowtype_migrate_postgres.apply db [ first; third ]);
      Alcotest.(check (option string))
        "an edited one" (Some "first")
        (match
           Rowtype_migrate_postgres.apply db
             [ m 20260101000000 "first" "create table a (n bigint)"; third ]
         with
        | Error (`Record (`Edited (m : Rowtype_migrate.migration))) ->
            Some m.name
        | Ok () | Error _ -> None);
      Alcotest.(check (option string))
        "a late one" (Some "second")
        (match
           Rowtype_migrate_postgres.apply db
             [ first; m 20260102000000 "second" "select 1"; third ]
         with
        | Error (`Record (`Late (m : Rowtype_migrate.migration))) -> Some m.name
        | Ok () | Error _ -> None);
      let st =
        ok_s
          (app_status db
             [
               m 20260101000000 "first" "changed";
               m 20260102000000 "second" "select 1";
               third;
             ])
      in
      Alcotest.(check (pair (list int) (list int)))
        "and a status says both"
        ([ 20260101000000 ], [ 20260102000000 ])
        (names st.edited, names st.late);
      ok (Pg.exec_raw db "update schema_migrations set checksum = null");
      ok_s (Rowtype_migrate_postgres.apply db [ first; third ]);
      Alcotest.(check (list (option string)))
        "unrecorded sums recorded"
        [ Some (Digest.to_hex (Digest.string first.sql)) ]
        (ok
           (Pg.run db
              (S.list ~params:S.int
                 ~row:S.(opt text)
                 "select checksum from schema_migrations where version = $1")
              (number first.version))))

(* A migration that fails leaves the database at the version before it:
   what it ran and its row rolled back, what follows it not run, said by
   its name, and the lock given up for the run that comes after the fix. *)
let test_a_failed_migration_stops_where_it_failed suite () =
  Db_target.with_postgres suite (fun target ->
      let db = Db_target.connect suite target
      and other = Db_target.connect suite target in
      Fun.protect
        ~finally:(fun () ->
          Pg.close db;
          Pg.close other)
        (fun () ->
          let m v name sql =
            {
              Rowtype_migrate.version = version v;
              name;
              kind = Transaction;
              sql;
            }
          in
          let first = m 20260101000000 "first" "create table a (n int)"
          and broken =
            m 20260102000000 "broken" "create table b (n int); selec 1"
          and third = m 20260103000000 "third" "create table c (n int)" in
          (match Rowtype_migrate_postgres.apply db [ first; broken; third ] with
          | Ok () -> Alcotest.fail "a broken migration was applied"
          | Error (`Migration_failed ((m : Rowtype_migrate.migration), _)) ->
              Alcotest.(check string) "named" "broken" m.name
          | Error e -> Alcotest.failf "not the migration's: %s" (words e));
          let st = ok_s (app_status db [ first; broken; third ]) in
          Alcotest.(check (list (pair int string)))
            "the one before it applied"
            [ (20260101000000, "first") ]
            (List.map (fun (v, n) -> (number v, n)) st.applied);
          Alcotest.(check (list (option bool)))
            "nothing of it or after it" [ Some false; Some false ]
            (List.map
               (fun name ->
                 ok
                   (Pg.run db
                      (S.find_opt ~params:S.text ~row:S.bool
                         "select to_regclass($1) is not null")
                      name))
               [ "b"; "c" ]);
          Alcotest.(check bool)
            "the lock given up" true
            (ok
               (Pg.run other
                  (S.find ~params:S.int ~row:S.bool
                     "select pg_try_advisory_lock($1)")
                  Rowtype_migrate_postgres.default_lock));
          ok
            (Pg.run other
               (S.exec ~params:S.int "select pg_advisory_unlock($1)")
               Rowtype_migrate_postgres.default_lock);
          let fixed =
            [ first; m 20260102000000 "broken" "create table b (n int)"; third ]
          in
          ok_s (Rowtype_migrate_postgres.apply db fixed);
          Alcotest.(check int)
            "and the fix runs" 3
            (List.length (ok_s (app_status db fixed)).applied)))

(* A file that ends the transaction it runs in is refused, whether what
   follows its [commit] fails, succeeds, or begins another: its record is
   removed, so the database does not say it is applied, and the refusal
   names the directive a file outside a transaction says it is with. *)
let test_a_migration_that_ends_its_transaction_is_refused suite () =
  List.iter
    (fun sql ->
      on_db suite [] (fun db ->
          let first =
            {
              Rowtype_migrate.version = version 20260101000000;
              name = "first";
              kind = Transaction;
              sql = "create table a (n int)";
            }
          and ends =
            {
              Rowtype_migrate.version = version 20260102000000;
              name = "ends";
              kind = Transaction;
              sql;
            }
          in
          (match Rowtype_migrate_postgres.apply db [ first; ends ] with
          | Ok () -> Alcotest.failf "applied: %s" sql
          | Error (`Migration_failed ((m, _) as e)) ->
              Alcotest.(check string) "named" "ends" m.name;
              Alcotest.(check bool)
                ("names the directive: " ^ words (`Migration_failed e))
                true
                (contains
                   (words (`Migration_failed e))
                   "-- rowtype-migrate: no transaction")
          | Error e -> Alcotest.failf "not the migration's: %s" (words e));
          let st = ok_s (app_status db [ first; ends ]) in
          Alcotest.(check (list int))
            ("applied, after " ^ sql) [ 20260101000000 ]
            (List.map (fun (v, _) -> number v) st.applied);
          Alcotest.(check (list int))
            "pending" [ 20260102000000 ]
            (List.map
               (fun (m : Rowtype_migrate.migration) -> number m.version)
               st.pending)))
    [
      "create table b (n int); commit; select 1/0;";
      "create table b (n int); commit;";
      "create table b (n int); commit; begin; create table c (n int);";
    ]

(* A migration whose connection is lost is the failure told, by its name,
   rather than the lock's release that cannot follow it. *)
let test_a_lost_connection_names_its_migration suite () =
  on_db suite [] (fun db ->
      match
        Rowtype_migrate_postgres.apply db
          [
            {
              Rowtype_migrate.version = version 20260101000000;
              name = "lost";
              kind = Transaction;
              sql = "select pg_terminate_backend(pg_backend_pid())";
            };
          ]
      with
      | Ok () -> Alcotest.fail "a lost connection migrated"
      | Error (`Migration_failed ((m : Rowtype_migrate.migration), _)) ->
          Alcotest.(check string) "named" "lost" m.name
      | Error e -> Alcotest.failf "not the migration's: %s" (words e))

(* The advisory lock is the session's, and ends with its backend: a
   connection lost between two migrations and made again holds no lock, so
   the run stops there, saying so, rather than migrate beside another
   process. The backend is ended once the first migration is applied and
   its session reset, before the second begins. *)
let test_a_run_that_loses_its_lock_stops suite () =
  Db_target.with_postgres suite (fun target ->
      let pid = ref None and resets = ref 0 in
      let observe =
        {
          Pg.around =
            (fun sql run ->
              let answer = run () in
              if String.starts_with ~prefix:"reset all" sql then (
                incr resets;
                if !resets = 1 then
                  Option.iter
                    (fun pid ->
                      Db_target.admin suite (fun admin ->
                          ignore
                            (ok
                               (Pg.run admin
                                  (S.find ~params:S.int ~row:S.bool
                                     "select pg_terminate_backend($1)")
                                  pid)
                              : bool)))
                    !pid);
              answer);
        }
      in
      let db =
        ok
          (Pg.connect ~sw:(Db_target.sw suite) ~net:(Db_target.net suite)
             ~mono_clock:(Db_target.mono suite) ~observe target)
      in
      Fun.protect
        ~finally:(fun () -> Pg.close db)
        (fun () ->
          pid :=
            Some
              (ok
                 (Pg.run db
                    (S.find ~params:S.unit ~row:S.int "select pg_backend_pid()")
                    ()));
          let m v name =
            {
              Rowtype_migrate.version = version v;
              name;
              kind = Transaction;
              sql = Printf.sprintf "create table %s (n int)" name;
            }
          in
          (match
             Rowtype_migrate_postgres.apply db
               [ m 20260101000000 "first"; m 20260102000000 "second" ]
           with
          | Error (`Lock `Lost) -> ()
          | Ok () -> Alcotest.fail "migrated on after its lock was lost"
          | Error e -> Alcotest.failf "not the lock's: %s" (words e));
          let other = Db_target.connect suite target in
          Fun.protect
            ~finally:(fun () -> Pg.close other)
            (fun () ->
              Alcotest.(check (list (option bool)))
                "the first applied, and the second not"
                [ Some true; Some false ]
                (List.map
                   (fun table ->
                     ok
                       (Pg.run other
                          (S.find_opt ~params:S.text ~row:S.bool
                             "select to_regclass($1) is not null")
                          table))
                   [ "first"; "second" ]))))

(* What Postgres refuses inside a transaction runs on its own, and is
   recorded once it has; a run cut off before the row runs the file again,
   which is why it is written to run twice. *)
let test_a_migration_can_run_outside_a_transaction suite () =
  on_db suite [] (fun db ->
      let table =
        {
          Rowtype_migrate.version = version 20260101000000;
          name = "table";
          kind = Transaction;
          sql = "create table t (n int)";
        }
      and index kind =
        {
          Rowtype_migrate.version = version 20260102000000;
          name = "index";
          kind;
          sql = "create index concurrently if not exists t_n on t (n)";
        }
      in
      Alcotest.(check bool)
        "refused inside one" false
        (Result.is_ok
           (Rowtype_migrate_postgres.apply db [ table; index Transaction ]));
      ok_s (Rowtype_migrate_postgres.apply db [ table; index No_transaction ]);
      let recorded () =
        ok
          (Pg.run db
             (S.list ~params:S.unit ~row:S.int
                "select version from schema_migrations order by version")
             ())
      in
      Alcotest.(check (list int))
        "and recorded"
        [ 20260101000000; 20260102000000 ]
        (recorded ());
      ok
        (Pg.exec_raw db
           "delete from schema_migrations where version = 20260102000000");
      ok_s (Rowtype_migrate_postgres.apply db [ table; index No_transaction ]);
      Alcotest.(check (list int))
        "run again where its row was lost"
        [ 20260101000000; 20260102000000 ]
        (recorded ()))

(* A baseline stands for the migrations it replaced: a database that ran
   them takes it as applied and their rows as history, a database made after
   it runs it -- in the session a pg_dump leaves, which is put back for what
   follows -- and a database behind it is refused, by all three readers. *)
let test_a_baseline_stands_for_what_it_replaced suite () =
  let m v name kind sql =
    { Rowtype_migrate.version = version v; name; kind; sql }
  in
  let a = m 20260101000000 "a" Transaction "create table a (n int)"
  and b = m 20260102000000 "b" Transaction "insert into a values (1)"
  and c = m 20260103000000 "c" Transaction "create table c (n int)" in
  let baseline =
    m 20260102000000 "baseline" Baseline
      "-- rowtype-migrate: baseline\n\
       select pg_catalog.set_config('search_path', '', false);\n\
       create table public.a (n int);\n\
       insert into public.a values (1);\n"
  in
  let squashed = [ baseline; c ] in
  on_db suite [] (fun db ->
      ok_s (Rowtype_migrate_postgres.apply db [ a; b ]);
      ok_s (Rowtype_migrate_postgres.apply db squashed);
      let st = ok_s (app_status db squashed) in
      Alcotest.(check (pair (list int) (list int)))
        "what it replaced is history, not unknown" ([], [])
        (numbers st.unknown, names st.edited);
      Alcotest.(check int) "and the rest applied" 3 (List.length st.applied);
      Alcotest.(check (option int))
        "and nothing behind" None
        (Option.map
           (fun (m : Rowtype_migrate.migration) -> number m.version)
           st.behind));
  on_db suite [] (fun db ->
      ok_s (Rowtype_migrate_postgres.apply db squashed);
      Alcotest.(check int)
        "made from the baseline, rows and all" 1
        (ok
           (Pg.run db
              (S.find ~params:S.unit ~row:S.int "select count(*)::int from a")
              ()));
      Alcotest.(check (list int))
        "and recorded at its version"
        [ 20260102000000; 20260103000000 ]
        (ok
           (Pg.run db
              (S.list ~params:S.unit ~row:S.int
                 "select version from schema_migrations order by version")
              ()));
      (* A database made from the baseline ran the baseline, so its text is
         held to what ran, as any migration's is. *)
      let edited =
        { baseline with sql = baseline.sql ^ "create table d (n int);\n" }
      in
      (match Rowtype_migrate_postgres.apply db [ edited; c ] with
      | Error (`Record (`Edited m)) ->
          Alcotest.(check string)
            "the baseline, edited" "baseline" m.Rowtype_migrate.name
      | Ok () -> Alcotest.fail "an edited baseline was accepted"
      | Error e -> Alcotest.failf "not an edit: %s" (words e));
      Alcotest.(check (list int))
        "and a status says" [ 20260102000000 ]
        (names (ok_s (app_status db [ edited; c ])).edited));
  on_db suite [] (fun db ->
      ok_s (Rowtype_migrate_postgres.apply db [ a ]);
      Alcotest.(check bool)
        "behind it, run refuses" true
        (match Rowtype_migrate_postgres.apply db squashed with
        | Error (`Record (`Behind _)) -> true
        | Ok () | Error _ -> false);
      Alcotest.(check (option int))
        "and a status says" (Some 20260102000000)
        (Option.map
           (fun (m : Rowtype_migrate.migration) -> number m.version)
           (ok_s (app_status db squashed)).behind));
  (* A migration may be named anything, baseline among them: what it ran
     below the baseline's version says the baseline did not run there. *)
  on_db suite [] (fun db ->
      ok_s
        (Rowtype_migrate_postgres.apply db [ a; { b with name = "baseline" } ]);
      ok_s (Rowtype_migrate_postgres.apply db squashed);
      let st = ok_s (app_status db squashed) in
      Alcotest.(check (pair (list int) (list int)))
        "one named baseline is history too" ([], [])
        (numbers st.unknown, names st.edited))

(* What a migration sets for its session ends with it, in a transaction or
   outside one: the schema is the same whether the next migration runs in
   the same run or in another. *)
let test_what_a_migration_sets_ends_with_it suite () =
  let m v name kind sql =
    { Rowtype_migrate.version = version v; name; kind; sql }
  in
  on_db suite [ "create schema other" ] (fun db ->
      ok_s
        (Rowtype_migrate_postgres.apply ~table:"public.schema_migrations" db
           [
             m 20260101000000 "moves" Transaction
               "set search_path = other; create table x (n int)";
             m 20260102000000 "after" Transaction "create table y (n int)";
             m 20260103000000 "moves_outside" No_transaction
               "set search_path = other";
             m 20260104000000 "after_outside" Transaction
               "create table z (n int)";
           ]);
      let schema name =
        ok
          (Pg.run db
             (S.find_opt ~params:S.text ~row:S.text
                "select table_schema::text from information_schema.tables \
                 where table_name = $1")
             name)
      in
      Alcotest.(check (list (option string)))
        "each where its own session puts it"
        [ Some "other"; Some "public"; Some "public" ]
        (List.map schema [ "x"; "y"; "z" ]))

(* A record may be kept in a table of its own, in a schema of its own, so
   two applications can share a database; a name that would have to be
   quoted is refused, since it goes into the statements as it is. *)
let test_a_record_can_have_a_table_of_its_own suite () =
  on_db suite [ "create schema app" ] (fun db ->
      let one =
        {
          Rowtype_migrate.version = version 20260101000000;
          name = "one";
          kind = Transaction;
          sql = "create table app.one (n int)";
        }
      in
      ok_s (Rowtype_migrate_postgres.apply ~table:"app.migrations" db [ one ]);
      let exists name =
        ok
          (Pg.run db
             (S.find ~params:S.text ~row:S.bool
                "select to_regclass($1) is not null")
             name)
      in
      Alcotest.(check (pair bool bool))
        "kept there, and nowhere else" (true, false)
        (exists "app.migrations", exists "schema_migrations");
      let st = ok_s (app_status ~table:"app.migrations" db [ one ]) in
      Alcotest.(check int) "read back from it" 1 (List.length st.applied);
      Alcotest.(check bool)
        "a name that is not a table's" true
        (match
           Rowtype_migrate_postgres.apply ~table:"m; drop table app.one" db
             [ one ]
         with
        | Error (`Invalid_argument _) -> true
        | Ok () | Error _ -> false);
      Alcotest.(check (option string))
        "a name that starts with a digit, told what it lacks"
        (Some
           "\"1migrations\" is not a table's name: lower-case letters, digits \
            and underscores, starting with a letter or an underscore, after a \
            schema and a dot if it names one")
        (match
           Rowtype_migrate_postgres.apply ~table:"1migrations" db [ one ]
         with
        | Error (`Invalid_argument m) -> Some m
        | Ok () | Error _ -> None))

let on_server suite f url =
  f ~sw:(Db_target.sw suite) ~net:(Db_target.net suite)
    ~mono_clock:(Db_target.mono suite) url

let create ?if_missing suite =
  on_server suite (fun ~sw ~net ~mono_clock target ->
      Rowtype_migrate_postgres.create ~sw ~net ~mono_clock ?if_missing target)

(* The process manager a dump's or a squash's [pg_dump] runs through. *)
let process_mgr suite = Eio.Stdenv.process_mgr (Db_target.env suite)

(* A database is made and dropped by its URL, and one that is not there is
   said so, with the command that makes it. *)
let test_a_database_is_made_and_dropped suite () =
  let name = Printf.sprintf "rowtype_migrate_made_%d" (Unix.getpid ()) in
  let url = Db_target.on_database suite name in
  let connects () =
    Rowtype_migrate_postgres.run (Db_target.env suite) url (fun _ -> Ok ())
  in
  (match connects () with
  | Ok () -> Alcotest.fail "a database there before it was made"
  | Error (`No_database missing) ->
      Alcotest.(check string) "names it" name missing
  | Error e -> Alcotest.failf "not said missing: %s" (words e));
  ok_s (create suite url);
  Fun.protect
    ~finally:(fun () ->
      ok_s (on_server suite Rowtype_migrate_postgres.drop url))
    (fun () ->
      ok_s (connects ());
      Alcotest.(check bool) "made twice" false (Result.is_ok (create suite url));
      ok_s (create ~if_missing:true suite url);
      ok_s (connects ()));
  ok_s (on_server suite Rowtype_migrate_postgres.drop url);
  Alcotest.(check bool) "and gone" false (Result.is_ok (connects ()));
  ok_s (on_server suite Rowtype_migrate_postgres.drop url);
  Fun.protect
    ~finally:(fun () ->
      ok_s (on_server suite Rowtype_migrate_postgres.drop url))
    (fun () ->
      ok_s (create ~if_missing:true suite url);
      ok_s (connects ()))

(* Two processes migrating one database at once take turns under the
   advisory lock: both succeed, and every migration runs once. *)
let test_two_migrators_take_turns suite () =
  Db_target.with_postgres suite (fun target ->
      let a = connect suite target and b = connect suite target in
      Fun.protect
        ~finally:(fun () ->
          Pg.close a;
          Pg.close b)
        (fun () ->
          let m v name sql =
            {
              Rowtype_migrate.version = version v;
              name;
              kind = Transaction;
              sql;
            }
          in
          let migrations =
            [
              m 20260101000000 "slow"
                "select pg_sleep(0.2); create table once (n int)";
              m 20260102000000 "after" "insert into once values (1)";
            ]
          in
          let first, second =
            Eio.Fiber.pair
              (fun () -> Rowtype_migrate_postgres.apply a migrations)
              (fun () -> Rowtype_migrate_postgres.apply b migrations)
          in
          List.iter
            (function
              | Ok () -> () | Error m -> Alcotest.failf "refused: %s" (words m))
            [ first; second ];
          Alcotest.(check int)
            "each migration ran once" 1
            (ok
               (Pg.run a
                  (S.find ~params:S.unit ~row:S.int "select count(*) from once")
                  ()))))

(* The pg_dump a squash runs must be the server's own version, which only
   the suite's runner can name: [make test] names the container's. *)
(* A library's migrations, in one call. *)
let library name migrations =
  match Rowtype_migrate.source name migrations with
  | Ok l -> l
  | Error e -> Alcotest.failf "no source %s: %s" name (words e)

let migration v name sql =
  { Rowtype_migrate.version = version v; name; kind = Transaction; sql }

let recorded db =
  ok
    (Pg.run db
       (S.list ~params:S.unit
          ~row:S.(t3 text int text)
          "select source, version, name from schema_migrations order by \
           source, version")
       ())

(* A library is a history of its own: its migration older than the
   application's last is applied, not refused as late, and each source's rows
   say whose they are. *)
let test_a_library_is_a_history_of_its_own suite () =
  on_db suite [] (fun db ->
      let app =
        [ migration 20260201000000 "orders" "create table orders ()" ]
      in
      ok_s (Rowtype_migrate_postgres.apply db app);
      let spool =
        library "spool"
          [ migration 20260101000000 "jobs" "create table spool_jobs ()" ]
      in
      ok_s (Rowtype_migrate_postgres.apply ~libraries:[ spool ] db app);
      Alcotest.(check (list (triple string int string)))
        "each row its source's"
        [ ("app", 20260201000000, "orders"); ("spool", 20260101000000, "jobs") ]
        (recorded db);
      let statuses =
        ok_s (Rowtype_migrate_postgres.status ~libraries:[ spool ] db app)
      in
      Alcotest.(check (list string))
        "a status for each, the application's last" [ "spool"; "app" ]
        (List.map (fun (st : Rowtype_migrate.status) -> st.source) statuses))

(* Within a source the checks hold as they always did: a migration older
   than one its own source applied is late. *)
let test_a_source_is_still_held_to_its_order suite () =
  on_db suite [] (fun db ->
      let later = migration 20260102000000 "later" "select 1" in
      ok_s
        (Rowtype_migrate_postgres.apply
           ~libraries:[ library "spool" [ later ] ]
           db []);
      let earlier = migration 20260101000000 "earlier" "select 1" in
      match
        Rowtype_migrate_postgres.apply
          ~libraries:[ library "spool" [ earlier; later ] ]
          db []
      with
      | Error (`Record (`Late m)) ->
          Alcotest.(check string) "the late one" "earlier" m.name
      | Ok () -> Alcotest.fail "a late migration within a source ran"
      | Error e -> Alcotest.failf "refused otherwise: %s" (words e))

(* The libraries run first, so the application's migrations may stand on
   their tables; and a source given twice is refused. *)
let test_libraries_run_before_the_application suite () =
  on_db suite [] (fun db ->
      let spool =
        library "spool"
          [
            migration 20260301000000 "jobs"
              "create table spool_jobs (id bigint primary key)";
          ]
      in
      ok_s
        (Rowtype_migrate_postgres.apply ~libraries:[ spool ] db
           [
             migration 20260101000000 "orders"
               "create table orders (job bigint references spool_jobs (id))";
           ]);
      match
        Rowtype_migrate_postgres.apply ~libraries:[ spool; spool ] db []
      with
      | Error (`Invalid_argument _) -> ()
      | Ok () | Error _ -> Alcotest.fail "a source given twice was taken")

(* A record kept before sources were is given them on the next run, every
   row the application's, and the key is the source and the version, so a
   library may use a version the application has. *)
let test_an_old_record_is_given_sources suite () =
  on_db suite
    [
      "create table schema_migrations (version bigint primary key, name text \
       not null, applied_at timestamptz not null default now(), checksum text)";
    ] (fun db ->
      let first = migration 20260101000000 "first" "create table first ()" in
      ok
        (Pg.run db
           (S.exec
              ~params:S.(t2 text text)
              "insert into schema_migrations (version, name, checksum) values \
               (20260101000000, $1, $2)")
           ("first", Digest.to_hex (Digest.string first.sql)));
      ok (Pg.exec_raw db first.sql);
      let spool =
        library "spool"
          [ migration 20260101000000 "jobs" "create table spool_jobs ()" ]
      in
      ok_s (Rowtype_migrate_postgres.apply ~libraries:[ spool ] db [ first ]);
      Alcotest.(check (list (triple string int string)))
        "the old row the application's, beside the library's"
        [ ("app", 20260101000000, "first"); ("spool", 20260101000000, "jobs") ]
        (recorded db))

(* A command a runner names wins; else the suite's own server's pg_dump. *)
let pg_dump suite =
  match Sys.getenv_opt "ROWTYPE_TEST_PG_DUMP" with
  | Some command -> Some command
  | None -> Db_target.pg_dump suite

(* A dump is what the migrations make from nothing, the same on every run,
   with the versions of the server and of pg_dump left out, and never what
   the database the URL names holds. *)
let test_a_dump_is_what_the_migrations_make suite () =
  match pg_dump suite with
  | None ->
      print_endline
        "  [dump skipped: no pg_dump of the server's version -- the server \
         runs in no container named, and ROWTYPE_TEST_PG_DUMP names none]";
      Alcotest.skip ()
  | Some pg_dump ->
      let migrations =
        [
          {
            Rowtype_migrate.version = version 20260101000000;
            name = "a";
            kind = Transaction;
            sql = "create table made (n int)";
          };
        ]
      in
      Db_target.with_postgres suite (fun target ->
          let db = Db_target.connect suite target in
          ok (Pg.exec_raw db "create table drifted (n int)");
          Pg.close db;
          let dump () =
            ok_s
              (Rowtype_migrate_postgres.dump ~sw:(Db_target.sw suite)
                 ~net:(Db_target.net suite) ~mono_clock:(Db_target.mono suite)
                 ~process_mgr:(process_mgr suite) ~pg_dump
                 ~restrict_key:"rowtype" ~migrations target)
          in
          let first = dump () in
          Alcotest.(check string) "the same on every run" first (dump ());
          Alcotest.(check (list bool))
            "the migration's table, the record's, no drift, no versions"
            [ true; true; false; false ]
            (List.map (contains first)
               [
                 "CREATE TABLE public.made";
                 "CREATE TABLE public.schema_migrations";
                 "drifted";
                 "-- Dumped";
               ]))

(* An executable shell script of the given body, standing in for pg_dump. *)
let script body =
  let dir = Filename.temp_dir "stand_in" "" in
  let path = Filename.concat dir "pg_dump" in
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc ("#!/bin/sh\n" ^ body ^ "\n"));
  Unix.chmod path 0o755;
  at_exit (fun () ->
      Sys.remove path;
      Sys.rmdir dir);
  path

let dump_with suite target ~pg_dump ~migrations =
  Rowtype_migrate_postgres.dump ~sw:(Db_target.sw suite)
    ~net:(Db_target.net suite) ~mono_clock:(Db_target.mono suite)
    ~process_mgr:(process_mgr suite) ~pg_dump ~restrict_key:"rowtype"
    ~migrations target

(* A pg_dump that fails is named with what it said, and never with its
   arguments: the URL in them holds the password, which is masked even
   where the program says its arguments back. *)
(* An application's baseline leaves out what a library's own migrations
   make, so a database made from both never makes a library's table twice. *)
let test_a_squash_leaves_a_library_out suite () =
  match pg_dump suite with
  | None ->
      print_endline
        "  [squash skipped: no pg_dump of the server's version -- the server \
         runs in no container named, and ROWTYPE_TEST_PG_DUMP names none]";
      Alcotest.skip ()
  | Some pg_dump ->
      let spool =
        library "spool"
          [
            migration 20260101000000 "jobs"
              "create table spool_jobs (id bigint primary key)";
          ]
      in
      let history =
        [
          migration 20260201000000 "a" "create table a (n int)";
          migration 20260202000000 "later" "alter table a add column note text";
        ]
      in
      Db_target.with_postgres suite (fun target ->
          match
            Rowtype_migrate_postgres.squash ~sw:(Db_target.sw suite)
              ~net:(Db_target.net suite) ~mono_clock:(Db_target.mono suite)
              ~process_mgr:(process_mgr suite) ~libraries:[ spool ] ~pg_dump
              ~restrict_key:"rowtype" ~through:(version 20260201000000)
              ~migrations:history target
          with
          | Error m -> Alcotest.failf "the squash was refused: %s" (words m)
          | Ok baseline ->
              Alcotest.(check bool)
                "the application's table in it" true
                (contains baseline.sql "TABLE public.a");
              Alcotest.(check bool)
                "and the library's not" false
                (contains baseline.sql "spool_jobs"));
      (* What a library made beside its tables -- a view -- a baseline
         cannot tell from the application's own, so it is refused. *)
      let viewer =
        library "viewer"
          [ migration 20260101000000 "view" "create view v as select 1" ]
      in
      Db_target.with_postgres suite (fun target ->
          match
            Rowtype_migrate_postgres.squash ~sw:(Db_target.sw suite)
              ~net:(Db_target.net suite) ~mono_clock:(Db_target.mono suite)
              ~process_mgr:(process_mgr suite) ~libraries:[ viewer ] ~pg_dump
              ~restrict_key:"rowtype" ~through:(version 20260201000000)
              ~migrations:history target
          with
          | Error (`Invalid_argument _) -> ()
          | Ok _ -> Alcotest.fail "a library that made a view was squashed over"
          | Error e -> Alcotest.failf "refused otherwise: %s" (words e))

let test_a_failed_dump_names_no_password suite () =
  Db_target.with_postgres suite (fun target ->
      let password =
        match (target : Pg.Conninfo.t).password with
        | Some p -> p
        | None -> Alcotest.fail "ROWTYPE_TEST_PG names no password to keep out"
      in
      let echoes = script "echo \"pg_dump: error: refused $*\" >&2\nexit 2" in
      (match
         dump_with suite target
           ~pg_dump:(echoes ^ " --dbname={url}")
           ~migrations:[]
       with
      | Ok _ -> Alcotest.fail "a pg_dump that failed made a dump"
      | Error (`Dump m) ->
          List.iter
            (fun (what, says) ->
              Alcotest.(check bool) (what ^ ": " ^ m) true says)
            [
              ("the program", contains m echoes);
              ("how it exited", contains m "exited with 2");
              ("what it said", contains m "pg_dump: error: refused");
              ("the URL masked", contains m "<secret>");
              ("no password", not (contains m password));
            ]
      | Error e -> Alcotest.failf "not the dump's: %s" (words e));
      match
        dump_with suite target ~pg_dump:"rowtype_no_such_pg_dump --dbname={url}"
          ~migrations:[]
      with
      | Error (`Dump m) ->
          Alcotest.(check bool) m true (contains m "no such program")
      | Ok _ -> Alcotest.fail "a program that is not there made a dump"
      | Error e -> Alcotest.failf "not the dump's: %s" (words e))

(* A dump cancelled while pg_dump runs ends at once: the program is killed,
   the loop never waited on it, and the scratch database is dropped. The
   cancel waits for the program to say it started, so it lands in pg_dump
   however long the migrating before it took, and five seconds is far past
   a kill and short of the thirty the program sleeps. *)
let test_a_dump_cancelled_in_pg_dump_ends suite () =
  Db_target.with_postgres suite (fun target ->
      let started = Filename.temp_file "pg_dump" ".started" in
      Sys.remove started;
      let sleeps =
        script (Printf.sprintf "touch %s\nsleep 30" (Filename.quote started))
      in
      let mono = Db_target.mono suite in
      let rec in_pg_dump () =
        if not (Sys.file_exists started) then (
          Eio.Time.Mono.sleep_span mono Mtime.Span.(50 * ms);
          in_pg_dump ())
      in
      let cancelled = ref (Eio.Time.Mono.now mono) in
      let answer =
        Eio.Fiber.first
          (fun () ->
            ignore
              (dump_with suite target ~pg_dump:sleeps ~migrations:[]
                : (string, Rowtype_migrate.error) result);
            "finished")
          (fun () ->
            in_pg_dump ();
            cancelled := Eio.Time.Mono.now mono;
            "cancelled")
      in
      let took = Mtime.span !cancelled (Eio.Time.Mono.now mono) in
      if Sys.file_exists started then Sys.remove started;
      Alcotest.(check string) "the dump was cancelled" "cancelled" answer;
      Alcotest.(check bool)
        (Format.asprintf "at once: %a" Mtime.Span.pp took)
        true
        (Mtime.Span.is_shorter took ~than:Mtime.Span.(5 * s));
      Db_target.admin suite (fun db ->
          Alcotest.(check bool)
            "its scratch database is gone" false
            (ok
               (Pg.run db
                  (S.find ~params:S.unit ~row:S.bool
                     "select exists (select 1 from pg_database where datname ~ \
                      '^rowtype_migrate_[0-9a-f]+$')")
                  ()))))

(* A dump cancelled while it migrates drops its scratch database, and its
   fiber ends cancelled, as itself. *)
let test_a_cancelled_dump_leaves_nothing suite () =
  Db_target.with_postgres suite (fun target ->
      let migrations =
        [
          {
            Rowtype_migrate.version = version 20260101000000;
            name = "slow";
            kind = Transaction;
            sql = "select pg_sleep(5)";
          };
        ]
      in
      let answer =
        Eio.Fiber.first
          (fun () ->
            ignore
              (Rowtype_migrate_postgres.dump ~sw:(Db_target.sw suite)
                 ~net:(Db_target.net suite) ~mono_clock:(Db_target.mono suite)
                 ~process_mgr:(process_mgr suite) ~pg_dump:"true"
                 ~restrict_key:"rowtype" ~migrations target
                : (string, Rowtype_migrate.error) result);
            "finished")
          (fun () ->
            Eio.Time.Mono.sleep_span (Db_target.mono suite)
              Mtime.Span.(500 * ms);
            "cancelled")
      in
      Alcotest.(check string) "the dump was cancelled" "cancelled" answer;
      Db_target.admin suite (fun db ->
          Alcotest.(check bool)
            "its scratch database is gone" false
            (ok
               (Pg.run db
                  (S.find ~params:S.unit ~row:S.bool
                     "select exists (select 1 from pg_database where datname ~ \
                      '^rowtype_migrate_[0-9a-f]+$')")
                  ()))))

(* A squash's baseline stands for the history it replaced: a database made
   from it and what came after holds the schema and the rows the whole
   history makes, a database migrated before the squash takes the new list
   as its own, and a baseline that cannot be proved is not answered. *)
let test_a_squash_stands_for_its_history suite () =
  match pg_dump suite with
  | None ->
      print_endline
        "  [squash skipped: no pg_dump of the server's version -- the server \
         runs in no container named, and ROWTYPE_TEST_PG_DUMP names none]";
      Alcotest.skip ()
  | Some pg_dump ->
      let m v name sql =
        { Rowtype_migrate.version = version v; name; kind = Transaction; sql }
      in
      let history =
        [
          m 20260101000000 "a" "create table a (n int)";
          m 20260102000000 "rows" "insert into a values (1), (2)";
          m 20260103000000 "later" "alter table a add column note text";
        ]
      in
      Db_target.with_postgres suite (fun target ->
          let baseline =
            match
              Rowtype_migrate_postgres.squash ~sw:(Db_target.sw suite)
                ~net:(Db_target.net suite) ~mono_clock:(Db_target.mono suite)
                ~process_mgr:(process_mgr suite) ~pg_dump
                ~restrict_key:"rowtype" ~through:(version 20260102000000)
                ~migrations:history target
            with
            | Ok baseline -> baseline
            | Error m -> Alcotest.failf "the squash was refused: %s" (words m)
          in
          Alcotest.(check int)
            "its version is the last it replaced" 20260102000000
            (number baseline.version);
          let squashed =
            baseline
            :: List.filter
                 (fun (m : Rowtype_migrate.migration) ->
                   number m.version > 20260102000000)
                 history
          in
          let rows db =
            ok
              (Pg.run db
                 (S.list ~params:S.unit
                    ~row:S.(t2 int (opt text))
                    "select n, note from a order by n")
                 ())
          in
          (* A database made from nothing, from the squashed list. *)
          let fresh = connect suite target in
          Fun.protect
            ~finally:(fun () -> Pg.close fresh)
            (fun () ->
              (match Rowtype_migrate_postgres.apply fresh squashed with
              | Ok () -> ()
              | Error m ->
                  Alcotest.failf "the squashed list was refused: %s" (words m));
              Alcotest.(check (list (pair int (option string))))
                "the rows the history wrote, and its last column"
                [ (1, None); (2, None) ]
                (rows fresh)));
      (* A database migrated before the squash takes the new list. *)
      Db_target.with_postgres suite (fun target ->
          let before = connect suite target in
          Fun.protect
            ~finally:(fun () -> Pg.close before)
            (fun () ->
              (match Rowtype_migrate_postgres.apply before history with
              | Ok () -> ()
              | Error m ->
                  Alcotest.failf "the history was refused: %s" (words m));
              let baseline =
                match
                  Rowtype_migrate_postgres.squash ~sw:(Db_target.sw suite)
                    ~net:(Db_target.net suite)
                    ~mono_clock:(Db_target.mono suite)
                    ~process_mgr:(process_mgr suite) ~pg_dump
                    ~restrict_key:"rowtype" ~through:(version 20260102000000)
                    ~migrations:history target
                with
                | Ok b -> b
                | Error m ->
                    Alcotest.failf "the squash was refused: %s" (words m)
              in
              let squashed =
                baseline
                :: List.filter
                     (fun (m : Rowtype_migrate.migration) ->
                       number m.version > 20260102000000)
                     history
              in
              match Rowtype_migrate_postgres.apply before squashed with
              | Ok () -> ()
              | Error m ->
                  Alcotest.failf "a database from before was refused: %s"
                    (words m)));
      (* A migration after the baseline whose rows differ on every run makes
         two databases that cannot dump the same: nothing is squashed. *)
      Db_target.with_postgres suite (fun target ->
          match
            Rowtype_migrate_postgres.squash ~sw:(Db_target.sw suite)
              ~net:(Db_target.net suite) ~mono_clock:(Db_target.mono suite)
              ~process_mgr:(process_mgr suite) ~pg_dump ~restrict_key:"rowtype"
              ~through:(version 20260101000000)
              ~migrations:
                [
                  m 20260101000000 "a" "create table a (n float8)";
                  m 20260102000000 "chance" "insert into a select random()";
                ]
              target
          with
          | Error `Unproved -> ()
          | Ok _ ->
              Alcotest.fail "a baseline that is not the history was proved"
          | Error e -> Alcotest.failf "not unproved: %s" (words e))

(* A command's connection bounds its connect and nothing after it, since an
   administrator's statement runs as long as it takes: the driver's bound
   on every read is lifted once it is made. *)
let test_a_commands_connection_is_unbounded suite () =
  Db_target.with_postgres suite (fun target ->
      ok_s
        (Rowtype_migrate_postgres.run (Db_target.env suite) target (fun conn ->
             Alcotest.(check (option span))
               "no bound on what it runs" None (Pg.timeout conn);
             Ok ())))

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  (* The server is the one TEST_DATABASE_URL names, or one of the
     suite's own, removed as it ends. *)
  match
    Db_target.start env ~sw
      ?url:(Sys.getenv_opt Db_target.variable)
      ?container:(Sys.getenv_opt Db_target.container_variable)
      ()
  with
  | Error e ->
      prerr_endline ("no test database: " ^ Db_target.error_to_string e);
      exit 1
  | Ok suite ->
      Alcotest.run ~and_exit:false "rowtype-migrate"
        [
          ( "the runner",
            [
              Alcotest.test_case "a migration is unbounded" `Quick
                (test_a_migration_is_unbounded suite);
              Alcotest.test_case
                "a status says what is pending, and writes nothing" `Quick
                (test_a_status_says_what_is_pending_and_writes_nothing suite);
              Alcotest.test_case
                "a migration that ends its transaction is refused" `Quick
                (test_a_migration_that_ends_its_transaction_is_refused suite);
              Alcotest.test_case "a failed migration stops where it failed"
                `Quick
                (test_a_failed_migration_stops_where_it_failed suite);
              Alcotest.test_case "a lost connection names its migration" `Quick
                (test_a_lost_connection_names_its_migration suite);
              Alcotest.test_case "a run that loses its lock stops" `Quick
                (test_a_run_that_loses_its_lock_stops suite);
              Alcotest.test_case "a migration is held to what ran" `Quick
                (test_a_migration_is_held_to_what_ran suite);
              Alcotest.test_case "a migration can run outside a transaction"
                `Quick
                (test_a_migration_can_run_outside_a_transaction suite);
              Alcotest.test_case "a record can have a table of its own" `Quick
                (test_a_record_can_have_a_table_of_its_own suite);
              Alcotest.test_case "what a migration sets ends with it" `Quick
                (test_what_a_migration_sets_ends_with_it suite);
              Alcotest.test_case "a baseline stands for what it replaced" `Quick
                (test_a_baseline_stands_for_what_it_replaced suite);
              Alcotest.test_case "two migrators take turns" `Quick
                (test_two_migrators_take_turns suite);
              Alcotest.test_case "a dump is what the migrations make" `Quick
                (test_a_dump_is_what_the_migrations_make suite);
              Alcotest.test_case "a squash stands for its history" `Quick
                (test_a_squash_stands_for_its_history suite);
              Alcotest.test_case "a failed dump names no password" `Quick
                (test_a_failed_dump_names_no_password suite);
              Alcotest.test_case "a cancelled dump leaves nothing" `Quick
                (test_a_cancelled_dump_leaves_nothing suite);
              Alcotest.test_case "a dump cancelled in pg_dump ends" `Quick
                (test_a_dump_cancelled_in_pg_dump_ends suite);
            ] );
          ( "sources",
            [
              Alcotest.test_case "a library is a history of its own" `Quick
                (test_a_library_is_a_history_of_its_own suite);
              Alcotest.test_case "a source is still held to its order" `Quick
                (test_a_source_is_still_held_to_its_order suite);
              Alcotest.test_case "libraries run before the application" `Quick
                (test_libraries_run_before_the_application suite);
              Alcotest.test_case "an old record is given sources" `Quick
                (test_an_old_record_is_given_sources suite);
              Alcotest.test_case "a squash leaves a library out" `Quick
                (test_a_squash_leaves_a_library_out suite);
            ] );
          ( "the database",
            [
              Alcotest.test_case "a database is made and dropped" `Quick
                (test_a_database_is_made_and_dropped suite);
              Alcotest.test_case "a command's connection is unbounded" `Quick
                (test_a_commands_connection_is_unbounded suite);
            ] );
        ]
