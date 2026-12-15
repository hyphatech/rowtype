module S = Rowtype
module Pg = Rowtype_postgres

let ( let* ) = Result.bind

let ok = function
  | Ok v -> v
  | Error e -> Alcotest.failf "unexpected error: %s" (S.error_to_string e)

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    i + n <= h && (String.equal (String.sub haystack i n) needle || go (i + 1))
  in
  go 0

(* Each case gets a database of its own. See [db_target.ml]. *)
let on_db suite setup f =
  Db_target.with_postgres suite (fun target ->
      let db = Db_target.connect suite target in
      Fun.protect
        ~finally:(fun () -> Pg.close db)
        (fun () ->
          List.iter (fun s -> ok (Pg.exec_raw db s)) setup;
          f db))

(* One shape drives both binding and decoding, so a roundtrip is the test
   that matters: anything that disagrees between the two directions fails
   here. *)
let test_roundtrip_t4 suite () =
  on_db suite
    [ "create table t (a integer, b double precision, c text, d integer)" ]
    (fun db ->
      let shape = S.(t4 int float text (opt int)) in
      ok
        (Pg.run db
           (S.exec ~params:shape "insert into t values ($1, $2, $3, $4)")
           (42, 1.5, "hi", Some 7));
      match
        ok
          (Pg.run db
             (S.list ~params:S.unit ~row:shape "select a, b, c, d from t")
             ())
      with
      | [ (42, 1.5, "hi", Some 7) ] -> ()
      | rows -> Alcotest.failf "unexpected rows (%d)" (List.length rows))

let test_option_null suite () =
  on_db suite [ "create table t (a integer, b integer)" ] (fun db ->
      let shape = S.(t2 int (opt int)) in
      ok
        (Pg.run db
           (S.exec ~params:shape "insert into t values ($1, $2)")
           (1, None));
      ok
        (Pg.run db
           (S.exec ~params:shape "insert into t values ($1, $2)")
           (2, Some 9));
      match
        ok
          (Pg.run db
             (S.list ~params:S.unit ~row:shape "select a, b from t order by a")
             ())
      with
      | [ (1, None); (2, Some 9) ] -> ()
      | _ -> Alcotest.fail "NULL did not round-trip as None")

let test_find_opt suite () =
  on_db suite [ "create table t (k integer primary key, v text)" ] (fun db ->
      ok
        (Pg.run db
           (S.exec ~params:S.(t2 int text) "insert into t values ($1, $2)")
           (1, "one"));
      Alcotest.(check (option string))
        "present" (Some "one")
        (ok
           (Pg.run db
              (S.find_opt ~params:S.int ~row:S.text
                 "select v from t where k = $1")
              1));
      Alcotest.(check (option string))
        "absent" None
        (ok
           (Pg.run db
              (S.find_opt ~params:S.int ~row:S.text
                 "select v from t where k = $1")
              2));
      ok (Pg.exec_raw db "insert into t values (2, 'two')");
      match
        Pg.run db (S.find_opt ~params:S.unit ~row:S.text "select v from t") ()
      with
      | Error (`Db m | `Not_serializable m) ->
          Alcotest.(check bool)
            ("several, said: " ^ m) true (contains m "2 rows")
      | Error (`Conflict _) -> Alcotest.fail "not a conflict"
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok _ -> Alcotest.fail "several rows answered as one")

(* A uniqueness violation must be distinguishable from a real failure --
   that is what lets the HTTP layer answer 409 rather than 500, and what
   settles two writers racing for the same move. *)
let test_conflict_is_distinct suite () =
  on_db suite [ "create table u (k integer primary key)" ] (fun db ->
      ok (Pg.run db (S.exec ~params:S.int "insert into u values ($1)") 1);
      match Pg.run db (S.exec ~params:S.int "insert into u values ($1)") 1 with
      | Error (`Conflict _) -> ()
      | Error (`Db m | `Not_serializable m) ->
          Alcotest.failf "expected Conflict, got Db %S" m
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok () -> Alcotest.fail "duplicate insert was accepted")

(* And through a row, because that is how an [insert ... returning id] is
   run: a generated key read back on the ROW path, where a duplicate has to
   be a conflict just as it is on the DONE one. *)
let test_conflict_through_returning suite () =
  on_db suite [ "create table u (k integer primary key)" ] (fun db ->
      let first =
        ok
          (Pg.run db
             (S.find_opt ~params:S.int ~row:S.int
                "insert into u values ($1) returning k")
             1)
      in
      Alcotest.(check (option int)) "returns the key" (Some 1) first;
      match
        Pg.run db
          (S.find_opt ~params:S.int ~row:S.int
             "insert into u values ($1) returning k")
          1
      with
      | Error (`Conflict _) -> ()
      | Error (`Db m | `Not_serializable m) ->
          Alcotest.failf "expected Conflict, got Db %S" m
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok _ -> Alcotest.fail "duplicate insert was accepted")

(* Which constraint refused is the answer's meaning when a table has two:
   a duplicate address and a duplicate name are different sentences. *)
let test_a_conflict_names_its_constraint suite () =
  on_db suite
    [
      "create table users (email text constraint users_email_key unique, name \
       text constraint users_name_key unique)";
      "insert into users values ('a@b.c', 'ann')";
    ] (fun db ->
      let add =
        S.exec ~params:S.(t2 text text) "insert into users values ($1, $2)"
      in
      let refused_by args =
        match Pg.run db add args with
        | Error (`Conflict name) -> name
        | Error (`Db m | `Not_serializable m) ->
            Alcotest.failf "not a conflict: %s" m
        | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
            Alcotest.failf "the connection failed: %s" (S.error_to_string e)
        | Ok () -> Alcotest.fail "the duplicate was accepted"
      in
      Alcotest.(check (option string))
        "the address" (Some "users_email_key")
        (refused_by ("a@b.c", "bob"));
      Alcotest.(check (option string))
        "the name" (Some "users_name_key")
        (refused_by ("d@e.f", "ann")))

(* A constraint refuses because of other rows -- a key taken, a range
   overlapped, a parent missing or still referenced -- and that is the
   caller's answer; one about the row alone is the program's mistake. *)
let test_a_conflict_is_about_other_rows suite () =
  on_db suite
    [
      "create table parent (id int primary key)";
      "create table child (parent int constraint child_parent_fkey references \
       parent on delete restrict)";
      "create table booking (during int4range, constraint booking_overlap \
       exclude using gist (during with &&))";
      "create table person (name text not null, age int constraint \
       person_age_check check (age >= 0))";
      "insert into parent values (1)";
      "insert into child values (1)";
      "insert into booking values ('[1,5)')";
    ] (fun db ->
      let refusal sql =
        match Pg.run db (S.exec ~params:S.unit sql) () with
        | Error (`Conflict name) -> `Conflict name
        | Error (`Db _) -> `Db
        | Error (`Not_serializable m) -> Alcotest.failf "not serializable: %s" m
        | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
            Alcotest.failf "the connection failed: %s" (S.error_to_string e)
        | Ok () -> Alcotest.failf "accepted: %s" sql
      in
      let conflict = function `Conflict name -> name | `Db -> None in
      let is_db = function `Db -> true | `Conflict _ -> false in
      Alcotest.(check (option string))
        "a missing parent" (Some "child_parent_fkey")
        (conflict (refusal "insert into child values (2)"));
      Alcotest.(check (option string))
        "a parent still referenced" (Some "child_parent_fkey")
        (conflict (refusal "delete from parent where id = 1"));
      Alcotest.(check (option string))
        "an overlap" (Some "booking_overlap")
        (conflict (refusal "insert into booking values ('[3,8)')"));
      Alcotest.(check bool)
        "a NULL where none is allowed" true
        (is_db (refusal "insert into person values (null, 1)"));
      Alcotest.(check bool)
        "a value its check refuses" true
        (is_db (refusal "insert into person values ('ann', -1)")))

(* A fold sees what [run] would answer, in its order, without the list:
   a [list] statement's rows as they arrive, and a [find]'s one array. *)
let test_fold_is_run_without_the_list suite () =
  on_db suite [] (fun db ->
      let numbers =
        S.list ~params:S.int ~row:S.int
          "select g from generate_series(1, $1) g order by g"
      in
      let n = 10_000 in
      Alcotest.(check int)
        "every row, summed"
        (n * (n + 1) / 2)
        (ok (Pg.fold db numbers n ~init:0 ( + )));
      Alcotest.(check (list int))
        "in the order run answers"
        (ok (Pg.run db numbers 5))
        (List.rev (ok (Pg.fold db numbers 5 ~init:[] (fun acc x -> x :: acc))));
      let one_array =
        S.find ~params:S.unit ~row:(S.array S.int) "select array[3, 1, 2]"
      in
      Alcotest.(check (list int))
        "a find's array, element by element" [ 2; 1; 3 ]
        (ok (Pg.fold db one_array () ~init:[] (fun acc x -> x :: acc))))

(* A row that does not decode ends the fold as its answer: [f] sees the rows
   before it and none after, and the connection reads on. *)
let test_a_fold_stops_at_a_row_it_cannot_read suite () =
  on_db suite [] (fun db ->
      let mixed =
        S.list ~params:S.unit ~row:S.int
          "select v::int from (values ('1'), ('2'), (null), ('4')) t(v)"
      in
      let seen = ref [] in
      (match Pg.fold db mixed () ~init:() (fun () x -> seen := x :: !seen) with
      | Error (`Db _) -> ()
      | Error
          ( `Conflict _ | `Not_serializable _
          | `Connection `Closed
          | `Lost _ | `Unsent _ ) ->
          Alcotest.fail "not a decoding failure"
      | Ok () -> Alcotest.fail "a NULL read as an int");
      Alcotest.(check (list int)) "the rows before it" [ 2; 1 ] !seen;
      Alcotest.(check int)
        "and the connection reads on" 1
        (ok (Pg.run db (S.find ~params:S.unit ~row:S.int "select 1") ())))

(* A raise from a fold's function passes as itself, and leaves the
   connection closed, since its answer was read only in part; revived, it
   reads on. *)
let test_a_raise_from_a_fold_closes_the_connection suite () =
  on_db suite [] (fun db ->
      let three =
        S.list ~params:S.unit ~row:S.int "select generate_series(1, 3)"
      in
      (match Pg.fold db three () ~init:() (fun () _ -> raise Exit) with
      | exception Exit -> ()
      | Ok () | Error _ -> Alcotest.fail "the raise did not pass");
      (match Pg.run db (S.find ~params:S.unit ~row:S.int "select 1") () with
      | Error (`Connection `Closed) -> ()
      | Error
          ((`Db _ | `Conflict _ | `Not_serializable _ | `Lost _ | `Unsent _) as
           e) ->
          Alcotest.failf "after the raise, told as: %s" (S.error_to_string e)
      | Ok _ -> Alcotest.fail "the connection read on after the raise");
      ok (Pg.revive db);
      Alcotest.(check int)
        "revived, it reads on" 1
        (ok (Pg.run db (S.find ~params:S.unit ~row:S.int "select 1") ())))

(* [find] promises one row, and a statement that answers none or several is
   an error saying how many -- never the first of several, never a made-up
   absence. *)
let test_find_is_exactly_one_row suite () =
  on_db suite [ "create table t (n int)"; "insert into t values (1), (2)" ]
    (fun db ->
      let one sql = Pg.run db (S.find ~params:S.unit ~row:S.int sql) () in
      Alcotest.(check int)
        "one row" 3
        (ok (one "insert into t values (3) returning n"));
      let refused sql =
        match one sql with
        | Error (`Db m | `Not_serializable m) -> m
        | Error (`Conflict _) -> Alcotest.fail "not a conflict"
        | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
            Alcotest.failf "the connection failed: %s" (S.error_to_string e)
        | Ok n -> Alcotest.failf "answered %d" n
      in
      Alcotest.(check bool)
        "none, said" true
        (contains (refused "select n from t where n > 10") "0 rows");
      Alcotest.(check bool)
        "several, said" true
        (contains (refused "select n from t where n < 3") "2 rows"))

let test_type_mismatch_reported suite () =
  on_db suite [ "create table t (a text)"; "insert into t values ('x')" ]
    (fun db ->
      match
        Pg.run db (S.list ~params:S.unit ~row:S.int "select a from t") ()
      with
      | Error (`Db m | `Not_serializable m) ->
          Alcotest.(check bool)
            "names what was expected" true (contains m "INT");
          Alcotest.(check bool) "names the column" true (contains m "column 1")
      | Error (`Conflict _) ->
          Alcotest.fail "expected a decode error, got Conflict"
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok _ -> Alcotest.fail "decoded TEXT as INT")

(* A whole number in a float column arrives as "7", which must decode. *)
let test_a_whole_double_reads_as_a_float suite () =
  on_db suite
    [ "create table f (x double precision)"; "insert into f values (7)" ]
    (fun db ->
      Alcotest.(check (option (float 0.001)))
        "7 decodes as 7.0" (Some 7.0)
        (ok
           (Pg.run db
              (S.find_opt ~params:S.unit ~row:S.float "select x from f")
              ())))

(* A shape's values bind [$1], [$2], ... in the order the shape gives them.
   Getting that order wrong is silent -- the query stays valid SQL about the
   wrong columns -- so it is pinned by the values landing where they were
   sent. *)
let test_placeholder_order suite () =
  on_db suite [ "create table q (a integer, b integer, c text)" ] (fun db ->
      ok
        (Pg.run db
           (S.exec
              ~params:S.(t3 int int text)
              "insert into q (a, b, c) values ($1, $2, $3)")
           (1, 2, "three"));
      Alcotest.(check (option (triple int int string)))
        "in the order they were sent"
        (Some (1, 2, "three"))
        (ok
           (Pg.run db
              (S.find_opt ~params:S.unit
                 ~row:S.(t3 int int text)
                 "select a, b, c from q")
              ())))

(* A statement says [$1] as often as it asks about the value -- the
   library listing asks three columns about one account id -- and one value
   is bound for it. *)
let test_a_parameter_used_twice suite () =
  on_db suite [ "create table owned (a integer, b integer, c text)" ] (fun db ->
      ok
        (Pg.run db
           (S.exec
              ~params:S.(t3 int int text)
              "insert into owned (a, b, c) values ($1, $2, $3)")
           (5, 6, "seven"));
      Alcotest.(check (option string))
        "$1 twice, one value bound" (Some "seven")
        (ok
           (Pg.run db
              (S.find_opt ~params:S.int ~row:S.text
                 "select c from owned where a = $1 or b = $1")
              5)))

(* A statement reaches the database as written, so Postgres's own [?]
   operator is one a statement can use. *)
let test_a_question_mark_is_postgres_s suite () =
  on_db suite
    [
      "create table tagged (n integer, tags jsonb)";
      {|insert into tagged values (1, '{"go": 1}'), (2, '{"chess": 1}')|};
    ] (fun db ->
      Alcotest.(check (list int))
        "where tags ? $1" [ 1 ]
        (ok
           (Pg.run db
              (S.list ~params:S.text ~row:S.int
                 "select n from tagged where tags ? $1 order by n")
              "go")))

(* [run_many] is one round trip and all or nothing: every value applies,
   or the first failure is the answer and none does. *)
let test_run_many_is_all_or_nothing suite () =
  on_db suite [ "create table b (k int constraint b_k_key primary key)" ]
    (fun db ->
      let insert = S.exec ~params:S.int "insert into b values ($1)" in
      let rows () =
        ok
          (Pg.run db
             (S.find ~params:S.unit ~row:S.int "select count(*)::int from b")
             ())
      in
      ok (Pg.run_many db insert [ 1; 2; 3 ]);
      Alcotest.(check int) "every value" 3 (rows ());
      ok (Pg.run_many db insert []);
      Alcotest.(check int) "no values, nothing" 3 (rows ());
      (match Pg.run_many db insert [ 4; 1; 5 ] with
      | Error (`Conflict (Some "b_k_key")) -> ()
      | Error
          (( `Conflict _ | `Db _ | `Not_serializable _
           | `Connection `Closed
           | `Lost _ | `Unsent _ ) as e) ->
          Alcotest.failf "not the key's conflict: %s" (S.error_to_string e)
      | Ok () -> Alcotest.fail "a batch with a taken key applied");
      Alcotest.(check int) "a failure, nothing" 3 (rows ());
      let refused what = function
        | Error (`Db _) -> ()
        | Error
            (( `Conflict _ | `Not_serializable _
             | `Connection `Closed
             | `Lost _ | `Unsent _ ) as e) ->
            Alcotest.failf "%s, told as: %s" what (S.error_to_string e)
        | Ok () -> Alcotest.failf "%s ran" what
      in
      refused "a statement that answers a row"
        (Pg.run_many db
           (S.find ~params:S.int ~row:S.unit "select from b where k = $1")
           [ 1 ]);
      refused "a value that cannot be bound"
        (Pg.run_many db
           (S.exec ~params:(S.array (S.array S.int)) "select $1")
           [ [ [ 1 ] ] ]);
      Alcotest.(check int) "neither sent anything" 3 (rows ()))

(* [exec_count] is what makes a guarded update an answer: "did I get it",
   decided by the database in one statement. *)
let test_exec_count_counts_rows suite () =
  on_db suite
    [
      "create table g (k integer primary key, owner text)";
      "insert into g (k, owner) values (1, null)";
      "insert into g (k, owner) values (2, 'taken')";
    ] (fun db ->
      let claim =
        S.exec_count ~params:S.int
          "update g set owner = 'mine' where k = $1 and owner is null"
      in
      Alcotest.(check int) "claimed" 1 (ok (Pg.run db claim 1));
      Alcotest.(check int) "already taken" 0 (ok (Pg.run db claim 2)))

(* A value the database holds and this program cannot read -- an enum
   label nobody taught it -- is a decode error naming the column, never a
   raise and never a guess. *)
let test_parse_refuses_what_it_cannot_read suite () =
  on_db suite
    [
      "create table e (c text, b boolean)"; "insert into e values ('red', true)";
    ] (fun db ->
      let colour =
        S.parse S.text
          ~parse:(function "red" -> Ok `Red | _ -> Error "not a colour")
          ~print:(fun `Red -> "red")
      in
      Alcotest.(check bool)
        "red reads, and so does true" true
        (match
           Pg.run db
             (S.find_opt ~params:S.unit
                ~row:S.(t2 colour bool)
                "select c, b from e")
             ()
         with
        | Ok (Some (`Red, true)) -> true
        | _ -> false);
      ok (Pg.exec_raw db "insert into e values ('blue', false)");
      match
        Pg.run db
          (S.list ~params:S.unit ~row:colour "select c from e order by c")
          ()
      with
      | Error (`Db m | `Not_serializable m) ->
          Alcotest.(check bool)
            ("names the column, and says why: " ^ m)
            true
            (contains m "column 1: not a colour")
      | Error (`Conflict _) -> Alcotest.fail "expected a decode error"
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok _ -> Alcotest.fail "decoded a value nothing reads")

(* Bytes go out and come back as themselves, every byte value among them --
   a NUL, a backslash, a quote, one past ASCII -- and the database holds
   the bytes that were sent, not their spelling. *)
let test_bytes_round_trip suite () =
  on_db suite [ "create table b (x bytea)" ] (fun db ->
      let every = String.init 256 Char.chr in
      ok (Pg.run db (S.exec ~params:S.bytes "insert into b values ($1)") every);
      Alcotest.(check (option string))
        "read back" (Some every)
        (ok
           (Pg.run db
              (S.find_opt ~params:S.unit ~row:S.bytes "select x from b")
              ()));
      Alcotest.(check (option bool))
        "and the database agrees about which bytes" (Some true)
        (ok
           (Pg.run db
              (S.find_opt ~params:S.bytes ~row:S.bool
                 "select $1 = decode('005c27ff', 'hex')")
              "\x00\\'\xff")))

(* What [verify] says of statements: [Ok], or every disagreement; a check
   that could not run fails the case. *)
let verified db statements =
  match Pg.verify db statements with
  | Ok () -> Ok ()
  | Error (`Disagreements problems) -> Error problems
  | Error (#S.error as e) ->
      Alcotest.failf "the check could not run: %s" (S.error_to_string e)

(* A statement's declared shapes against what the database says of it,
   without running it: what agrees passes -- an enum read by labels it has,
   or through a cast and written as text, a domain as what it is made
   from -- and each disagreement is named. *)
let test_statements_are_checked_against_the_database suite () =
  on_db suite
    [
      "create type colour as enum ('black', 'white')";
      "create domain points as int4";
      "create table v (n int4, c colour, p points, at timestamptz, d bytea)";
    ] (fun db ->
      let colour =
        S.enum
          (function `Black -> "black" | `White -> "white")
          [ `Black; `White ]
      in
      let right =
        [
          S.Any
            (S.find_opt ~params:S.int ~row:(S.t2 S.text S.int)
               "select c::colour::text, p from v where n = $1");
          S.Any
            (S.list ~params:S.unit
               ~row:(S.t3 S.text S.int Db_target.instant_us)
               "select c::text, p, at from v");
          S.Any
            (S.exec ~params:(S.t2 S.text S.bytes)
               "insert into v (c, d) values ($1::colour, $2)");
          S.Any (S.exec_count ~params:S.int "delete from v where n = $1");
          S.Any
            (S.list ~params:colour ~row:(S.array colour)
               "select array_agg(c) from v where c <> $1");
          (* A label only the database has is refused where a row holds
             it, and no disagreement. *)
          S.Any
            (S.list ~params:S.unit
               ~row:(S.enum Fun.id [ "black" ])
               "select c from v");
        ]
      in
      Alcotest.(check (result unit (list string)))
        "agreeing, passes" (Ok ()) (verified db right);
      let wrong =
        [
          S.Any (S.list ~params:S.unit ~row:S.int "select c from v");
          S.Any (S.list ~params:S.unit ~row:S.text "select c from v");
          S.Any (S.exec ~params:S.bool "delete from v where n = $1");
          S.Any (S.find_opt ~params:S.unit ~row:S.int "select n, p from v");
          S.Any (S.list ~params:S.unit ~row:S.int "selec n from v");
          S.Any
            (S.list ~params:S.unit
               ~row:(S.enum Fun.id [ "black"; "grey"; "red" ])
               "select c from v");
          S.Any
            (S.exec
               ~params:(S.enum Fun.id [ "white"; "white" ])
               "delete from v where c = $1");
          S.Any
            (S.list ~params:S.unit ~row:(S.enum Fun.id []) "select c from v");
          S.Any (S.list ~params:S.unit ~row:colour "select n from v");
          S.Any
            (S.list ~params:S.unit ~row:(S.array colour)
               "select array[n] from v");
          S.Any
            (S.list ~params:S.unit
               ~row:(S.array (S.enum Fun.id [ "grey" ]))
               "select array[c] from v");
        ]
      in
      match verified db wrong with
      | Ok () -> Alcotest.fail "every disagreement passed"
      | Error ps -> (
          Alcotest.(check int) "one problem each" 11 (List.length ps);
          List.iter2
            (fun p says -> Alcotest.(check bool) p true (contains p says))
            ps
            [
              "column 1 is colour, which int does not read";
              "column 1 is colour, which text does not read: a type the \
               database made: read an enum with Rowtype.enum, and cast any \
               other, as ::text";
              "parameter 1 is int4, which bool does not read";
              "1 columns declared, and the database has 2";
              "the database refuses it";
              "column 1 is colour, which has no label \"grey\", \"red\"";
              "parameter 1 gives two values the label \"white\"";
              "column 1 declares no labels";
              "column 1 is int4, which enum does not read";
              "column 1 is _int4, which an array of enum does not read";
              "column 1 is colour, which has no label \"grey\"";
            ];
          (* A check that cannot ask is its failure, and no statement is
             said to disagree. *)
          Pg.close db;
          match Pg.verify db (right @ wrong) with
          | Error (`Connection `Closed) -> ()
          | Error (`Disagreements ps) ->
              Alcotest.failf "a closed connection disagreed: %s"
                (String.concat "; " ps)
          | Error
              (`Db _ | `Conflict _ | `Not_serializable _ | `Lost _ | `Unsent _)
          | Ok () ->
              Alcotest.fail "a closed connection was checked"))

(* An array goes out as one parameter and comes back as a list, every
   element whatever it holds -- a comma, a quote, a backslash, a space, the
   word NULL -- and a NULL element only where it is one. *)
let test_arrays_round_trip suite () =
  on_db suite
    [
      "create table a (n smallint[], f real[], t text[], b bytea[], at \
       timestamptz[], k uuid[])";
    ] (fun db ->
      let texts =
        [ "a,b"; {|say "hi"|}; {|back\slash|}; " spaced "; "NULL"; "" ]
      in
      let bytes = [ "\x00\xff"; "" ] in
      let keys = [ "0190c0fe-0000-7000-8000-000000000001" ] in
      ok
        (Pg.run db
           (S.exec
              ~params:
                (S.t6 (S.array S.int)
                   (S.array (S.opt S.float))
                   (S.array S.text) (S.array S.bytes)
                   (S.array Db_target.instant_us)
                   (S.array S.text))
              "insert into a values ($1, $2, $3, $4, $5, $6)")
           ( [ 1; -2; 3 ],
             [ Some 1.5; None ],
             texts,
             bytes,
             [ 1_758_620_000_123_456 ],
             keys ));
      match
        ok
          (Pg.run db
             (S.find ~params:S.unit
                ~row:
                  (S.t6 (S.array S.int)
                     (S.array (S.opt S.float))
                     (S.array S.text) (S.array S.bytes)
                     (S.array Db_target.instant_us)
                     (S.array S.text))
                "select n, f, t, b, at, k from a")
             ())
      with
      | n, f, t, b, at, k ->
          Alcotest.(check (list int)) "integers" [ 1; -2; 3 ] n;
          Alcotest.(check (list (option (float 0.))))
            "floats, a NULL among them" [ Some 1.5; None ] f;
          Alcotest.(check (list string)) "text, whatever it holds" texts t;
          Alcotest.(check (list string)) "bytes" bytes b;
          Alcotest.(check (list int)) "instants" [ 1_758_620_000_123_456 ] at;
          Alcotest.(check (list string)) "keys" keys k)

(* An empty list is an empty array, and an array is a parameter wherever
   one is: [= any($1)] among them. *)
let test_an_array_is_a_parameter suite () =
  on_db suite
    [ "create table e (n int4)"; "insert into e values (1), (2), (3)" ]
    (fun db ->
      let among =
        S.list ~params:(S.array S.int) ~row:S.int
          "select n from e where n = any($1) order by n"
      in
      Alcotest.(check (list int))
        "any of them" [ 1; 3 ]
        (ok (Pg.run db among [ 3; 1 ]));
      Alcotest.(check (list int))
        "and of none, none" []
        (ok (Pg.run db among []));
      Alcotest.(check (list int))
        "an empty one reads back" []
        (ok
           (Pg.run db
              (S.find ~params:S.unit ~row:(S.array S.int) "select '{}'::int4[]")
              ())))

(* An element is one column: a shape of more is the statement's error, and
   nothing is sent. *)
let test_an_element_of_two_columns_is_refused suite () =
  on_db suite [] (fun db ->
      match
        Pg.run db
          (S.find ~params:(S.array (S.t2 S.int S.int)) ~row:S.int "select 1")
          [ (1, 2) ]
      with
      | Error (`Db m) -> Alcotest.(check bool) m true (contains m "one column")
      | Error
          ( `Conflict _ | `Not_serializable _
          | `Connection `Closed
          | `Lost _ | `Unsent _ ) ->
          Alcotest.fail "not the shape's error"
      | Ok _ -> Alcotest.fail "an array of pairs was sent")

(* The check reads an array by its element's type. *)
let test_arrays_are_checked_by_their_elements suite () =
  on_db suite [ "create table c (n smallint[], t text[])" ] (fun db ->
      Alcotest.(check (result unit (list string)))
        "agreeing" (Ok ())
        (verified db
           [
             S.Any
               (S.list ~params:(S.array S.text)
                  ~row:(S.t2 (S.array S.int) (S.array S.text))
                  "select n, t from c where t = $1");
           ]);
      let one_problem what row sql says =
        match verified db [ S.Any (S.list ~params:S.unit ~row sql) ] with
        | Error [ p ] -> Alcotest.(check bool) p true (contains p says)
        | Error ps -> Alcotest.failf "%s: %d problems" what (List.length ps)
        | Ok () -> Alcotest.failf "%s passed" what
      in
      one_problem "an array of text read as integers" (S.array S.int)
        "select t from c" "an array of int does not read";
      one_problem "an array of arrays"
        (S.array (S.array S.int))
        "select n from c" "no array of its own")

(* An instant goes out as UTC and comes back from Postgres' own output,
   whatever the session's time zone -- including one with a half-hour
   offset -- to the microsecond, before the epoch as after it. *)
let test_an_instant_round_trips suite () =
  on_db suite
    [ "create table i (t timestamptz)"; "set time zone 'Asia/Kolkata'" ]
    (fun db ->
      let moments =
        [
          0; 1_758_620_000_123_456; 1; -1; 951_782_400_000_000; -86_400_000_001;
        ]
      in
      List.iter
        (fun us ->
          ok (Pg.exec_raw db "delete from i");
          ok
            (Pg.run db
               (S.exec ~params:Db_target.instant_us "insert into i values ($1)")
               us);
          Alcotest.(check (option int))
            (string_of_int us) (Some us)
            (ok
               (Pg.run db
                  (S.find_opt ~params:S.unit ~row:Db_target.instant_us
                     "select t from i")
                  ())))
        moments;
      Alcotest.(check (option bool))
        "and the database agrees about which instant" (Some true)
        (ok
           (Pg.run db
              (S.find_opt ~params:Db_target.instant_us ~row:S.bool
                 "select $1::timestamptz = timestamptz '2025-09-23 \
                  09:33:20.123456+00'")
              1_758_620_000_123_456)))

(* A uuid and a JSON document are each their own type: written as their
   text, read back as Postgres writes them, and checked against the
   column's type. *)
let test_uuid_and_json_round_trip suite () =
  on_db suite [ "create table d (id uuid, doc json, data jsonb)" ] (fun db ->
      let id = "0190c0fe-7a1b-7c3d-8e4f-a0b1c2d3e4f5"
      and doc = {|{"b": [1, 2], "a": "x"}|} in
      let insert =
        S.exec
          ~params:S.(t3 Db_target.uuid_text json json)
          "insert into d values ($1, $2, $3)"
      and select =
        S.find ~params:S.unit
          ~row:S.(t3 Db_target.uuid_text json json)
          "select id, doc, data from d"
      in
      ok (Pg.run db insert (String.uppercase_ascii id, doc, doc));
      let read_id, read_doc, read_data = ok (Pg.run db select ()) in
      Alcotest.(check string) "a uuid, lowercase" id read_id;
      Alcotest.(check string) "json, as it was written" doc read_doc;
      Alcotest.(check string)
        "jsonb, as Postgres keeps it" {|{"a": "x", "b": [1, 2]}|} read_data;
      match verified db [ S.Any insert; S.Any select ] with
      | Ok () -> ()
      | Error ps -> Alcotest.failf "refused: %s" (String.concat "; " ps))

let test_arity () =
  Alcotest.(check int) "scalar" 1 (S.arity S.int);
  Alcotest.(check int) "unit" 0 (S.arity S.unit);
  Alcotest.(check int) "t3" 3 S.(arity (t3 int text float));
  Alcotest.(check int) "option is transparent" 1 S.(arity (opt int));
  Alcotest.(check int)
    "nested option" 4
    S.(arity (t3 int text (opt (t2 int int))))

let test_map_record suite () =
  on_db suite [ "create table p (x integer, y integer)" ] (fun db ->
      let shape =
        S.map (S.t2 S.int S.int)
          ~parse:(fun (x, y) -> (x, y))
          ~print:(fun (x, y) -> (x, y))
      in
      ok
        (Pg.run db
           (S.exec ~params:shape "insert into p values ($1, $2)")
           (3, 4));
      Alcotest.(check (option (pair int int)))
        "map roundtrip"
        (Some (3, 4))
        (ok
           (Pg.run db
              (S.find_opt ~params:S.unit ~row:shape "select x, y from p")
              ())))

(* A connection the server dropped -- a restart, a failover, an idle kill --
   answers its next statement with an error like any other, and is usable
   again once revived. *)
(* A caller's parameters reach the session, and a connection that keeps
   no statements, which reads every cell in text, reads a date and an
   interval in the styles the driver sets. A parameter giving one of those
   styles another value is refused before anything runs, since every cell
   of that kind would be misread. *)
let test_parameters_reach_the_session_but_the_styles suite () =
  Db_target.with_postgres suite (fun target ->
      let connect parameters =
        Pg.connect ~sw:(Db_target.sw suite) ~net:(Db_target.net suite)
          ~mono_clock:(Db_target.mono suite) ~statement_cache:0 ~parameters
          target
      in
      (match connect [ ("datestyle", "SQL, DMY") ] with
      | Error (`Db _) -> ()
      | Error
          (( `Conflict _ | `Not_serializable _ | `Connection _ | `Lost _
           | `Unsent _ ) as e) ->
          Alcotest.failf "another DateStyle, told as: %s" (S.error_to_string e)
      | Ok db ->
          Pg.close db;
          Alcotest.fail "another DateStyle was taken");
      let db = ok (connect [ ("application_name", "rowtype-test") ]) in
      Fun.protect
        ~finally:(fun () -> Pg.close db)
        (fun () ->
          let read =
            S.find ~params:S.unit
              ~row:S.(t3 text date interval)
              "select current_setting('application_name'), date '2026-10-06', \
               interval '1 month 2 days 3 seconds'"
          in
          let name, date, interval = ok (Pg.run db read ()) in
          Alcotest.(check string) "passed through" "rowtype-test" name;
          Alcotest.(check (triple int int int))
            "a date reads" (2026, 10, 6) date;
          Alcotest.(check (triple int int int))
            "an interval reads" (1, 2, 3_000_000)
            (interval.months, interval.days, interval.microseconds)))

let test_a_lost_connection_is_an_error suite () =
  on_db suite [] (fun db ->
      let pid =
        ok
          (Pg.run db
             (S.find_opt ~params:S.unit ~row:S.int "select pg_backend_pid()")
             ())
      in
      Db_target.admin suite (fun admin ->
          match pid with
          | None -> Alcotest.fail "no backend pid"
          | Some pid ->
              ignore
                (ok
                   (Pg.run admin
                      (S.list ~params:S.int ~row:S.bool
                         "select pg_terminate_backend($1)")
                      pid)
                  : bool list));
      (match Pg.exec_raw db "select 1" with
      | Error (`Lost _) -> ()
      | Error
          (( `Db _ | `Conflict _ | `Not_serializable _
           | `Connection `Closed
           | `Unsent _ ) as e) ->
          Alcotest.failf "a lost connection, told as: %s" (S.error_to_string e)
      | Ok () -> Alcotest.fail "a statement on a dropped connection succeeded");
      (* Closed by the failure, the next statement is never sent. *)
      (match Pg.exec_raw db "select 1" with
      | Error (`Connection `Closed) -> ()
      | Error
          ((`Db _ | `Conflict _ | `Not_serializable _ | `Lost _ | `Unsent _) as
           e) ->
          Alcotest.failf "a closed connection, told as: %s"
            (S.error_to_string e)
      | Ok () -> Alcotest.fail "a statement on a closed connection succeeded");
      ok (Pg.revive db);
      ok (Pg.exec_raw db "select 1"))

(* ------------------------------------------------------------------ *)
(* Transactions *)

module T = Rowtype_postgres.Transaction

let committed db =
  List.length
    (ok (Pg.run db (S.list ~params:S.unit ~row:S.int "select n from t") ()))

let insert db n = Pg.run db (S.exec ~params:S.int "insert into t values ($1)") n

exception Work_raised

(* A raise inside the work is a bug, not an answer: the transaction rolls
   back, the raise passes, and the connection reads on. *)
let test_a_raise_rolls_back_and_passes suite () =
  on_db suite [ "create table t (n int)" ] (fun db ->
      (match
         T.within db (fun db ->
             ok (insert db 1);
             raise Work_raised)
       with
      | exception Work_raised -> ()
      | Ok () | Error _ -> Alcotest.fail "the raise did not pass");
      Alcotest.(check int) "nothing was kept" 0 (committed db);
      ok (insert db 2);
      Alcotest.(check int) "and the connection writes on" 1 (committed db))

(* A caller whose own errors are an ordinary variant maps them once and tells
   the transaction's apart by its type, so a failure [within] gains later
   reaches every such match. *)
type outcome = Committed | Refused | Failed_transaction

let test_a_caller_names_the_transactions_failures suite () =
  let outcome = function
    | Ok () -> Committed
    | Error `Refused -> Refused
    | Error #T.failure -> Failed_transaction
  in
  let show = function
    | Committed -> "committed"
    | Refused -> "refused"
    | Failed_transaction -> "the transaction failed"
  in
  let check what expected answer =
    Alcotest.(check string) what (show expected) (show (outcome answer))
  in
  on_db suite
    [
      "create table t (n int, constraint u unique (n) deferrable initially \
       deferred)";
      "insert into t values (1)";
    ] (fun db ->
      let insert_or_refuse n db =
        Result.map_error (fun (_ : S.error) -> `Refused) (insert db n)
      in
      check "the work's own" Refused (T.within db (fun _ -> Error `Refused));
      check "the commit's" Failed_transaction (T.within db (insert_or_refuse 1));
      check "and a commit" Committed (T.within db (insert_or_refuse 2)))

(* A transaction cancelled inside its work keeps nothing and holds nothing:
   the cancellation passes as itself, and the connection takes the next
   transaction. *)
let test_a_cancelled_transaction_keeps_nothing suite () =
  on_db suite [ "create table t (n int)" ] (fun db ->
      let answer =
        Eio.Fiber.first
          (fun () ->
            ignore
              (T.within db (fun db ->
                   let* () = insert db 1 in
                   Pg.run db (S.exec ~params:S.unit "select pg_sleep(5)") ())
                : (unit, _) result);
            "finished")
          (fun () ->
            Eio.Time.Mono.sleep_span (Db_target.mono suite)
              Mtime.Span.(300 * ms);
            "cancelled")
      in
      Alcotest.(check string) "the work was cancelled" "cancelled" answer;
      (match T.within db (fun db -> insert db 2) with
      | Ok () -> ()
      | Error _ -> Alcotest.fail "the next transaction failed");
      Alcotest.(check int) "only the next one was kept" 1 (committed db))

(* A transaction cancelled between its statements, with nothing in flight,
   ends with its connection rather than stay open on it: the server holds
   nothing for it, and the next transaction makes the connection again.
   The cancel comes once the work has written, so where it lands does not
   depend on how fast the statement ran. *)
let test_a_transaction_cancelled_between_statements_ends suite () =
  Db_target.with_postgres suite (fun target ->
      let db = Db_target.connect suite target
      and other = Db_target.connect suite target in
      Fun.protect
        ~finally:(fun () ->
          Pg.close db;
          Pg.close other)
        (fun () ->
          ok (Pg.exec_raw db "create table t (n int)");
          let written, write = Eio.Promise.create () in
          Eio.Fiber.first
            (fun () ->
              ignore
                (T.within db (fun db ->
                     let* () = insert db 1 in
                     Eio.Promise.resolve write ();
                     Eio.Time.Mono.sleep_span (Db_target.mono suite)
                       Mtime.Span.(60 * s);
                     Ok ())
                  : (unit, _) result))
            (fun () -> Eio.Promise.await written);
          (match
             Pg.run db
               (S.find ~params:S.unit ~row:S.bool
                  "select pg_current_xact_id_if_assigned() is not null")
               ()
           with
          | Error (`Connection `Closed) -> ()
          | Ok true -> Alcotest.fail "the transaction is still open"
          | Ok false | Error _ -> Alcotest.fail "the connection was not closed");
          (* A session told to end lets its locks go a moment later, and one
             left in a transaction holds them as long as it stays: ten
             seconds is far past the one and short of the other. *)
          (match
             T.within other (fun other ->
                 let* () = Pg.exec_raw other "set local lock_timeout = '10s'" in
                 Pg.exec_raw other "lock table t in access exclusive mode")
           with
          | Ok () -> ()
          | Error _ -> Alcotest.fail "the cancelled transaction holds its lock");
          (match T.within db (fun db -> insert db 2) with
          | Ok () -> ()
          | Error _ -> Alcotest.fail "the next transaction failed");
          Alcotest.(check (list int))
            "another connection sees the next one alone" [ 2 ]
            (ok
               (Pg.run other
                  (S.list ~params:S.unit ~row:S.int "select n from t")
                  ()))))

(* A statement whose fiber is cancelled stops at the server too, rather
   than run on for nobody under whatever it holds. *)
let test_a_cancelled_statement_stops_at_the_server suite () =
  on_db suite [] (fun db ->
      let sleeping = "select pg_sleep(10) -- cancelled" in
      Eio.Fiber.first
        (fun () -> ignore (Pg.exec_raw db sleeping : (unit, _) result))
        (fun () ->
          Eio.Time.Mono.sleep_span (Db_target.mono suite) Mtime.Span.(300 * ms));
      let running () =
        Db_target.admin suite (fun admin ->
            ok
              (Pg.run admin
                 (S.find ~params:S.text ~row:S.int
                    "select count(*)::int from pg_stat_activity where query = \
                     $1")
                 sleeping))
      in
      (* The server ends it as soon as it reads the request, and leaves its
         row a moment after: a bound well under the ten seconds it sleeps. *)
      let rec stopped tries =
        running () = 0
        || tries > 0
           &&
           (Eio.Time.Mono.sleep_span (Db_target.mono suite)
              Mtime.Span.(100 * ms);
            stopped (tries - 1))
      in
      Alcotest.(check bool) "it stopped at the server" true (stopped 30))

(* A proxy between a client and the server that passes every byte both
   ways and counts the connections made through it, a cancel request being
   one of its own. A cancel request waits for the server to close it, so it
   is counted by the time it returns. *)
let with_counting_proxy suite (c : Pg.Conninfo.t) f =
  let net = Db_target.net suite in
  let addresses =
    match c.hosts with
    | { host = Tcp host; port; _ } :: _ ->
        Eio.Net.getaddrinfo_stream net host ~service:(string_of_int port)
    | _ -> Alcotest.fail "the test server is not on TCP"
  in
  let connections = ref 0 in
  Eio.Switch.run @@ fun sw ->
  let listening =
    Eio.Net.listen ~sw ~backlog:8 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listening with
    | `Tcp (_, port) -> port
    | `Unix _ -> Alcotest.fail "the proxy is not on TCP"
  in
  let pass client =
    incr connections;
    Eio.Switch.run @@ fun sw ->
    let server =
      match
        List.find_map
          (fun address ->
            match Eio.Net.connect ~sw net address with
            | flow -> Some flow
            | exception Eio.Io _ -> None)
          addresses
      with
      | Some flow -> flow
      | None -> Alcotest.fail "the proxy reaches no address of the server"
    in
    let rec copy from into b =
      let n = Eio.Flow.single_read from b in
      Eio.Flow.write into [ Cstruct.sub b 0 n ];
      copy from into b
    in
    try
      Eio.Fiber.first
        (fun () -> copy client server (Cstruct.create 65536))
        (fun () -> copy server client (Cstruct.create 65536))
    with End_of_file | Eio.Io _ -> ()
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Switch.run (fun sw ->
          let rec accept () =
            Eio.Net.accept_fork ~sw listening
              ~on_error:(fun _ -> ())
              (fun client _ -> pass client);
            accept ()
          in
          accept ()));
  f
    (Db_target.conninfo
       (Printf.sprintf "%s&host=127.0.0.1&hostaddr=&port=%d"
          (Pg.Conninfo.to_url c) port))
    connections

(* A statement whose fiber is cancelled is cancelled at the server once:
   one cancel request, the driver's, and no second one from this library
   on top of it. *)
let test_a_cancelled_statement_is_cancelled_once suite () =
  Db_target.with_postgres suite (fun target ->
      with_counting_proxy suite target (fun url connections ->
          let db = Db_target.connect suite url in
          Fun.protect
            ~finally:(fun () -> Pg.close db)
            (fun () ->
              let sleeping = "select pg_sleep(10) -- cancelled once" in
              let made = !connections in
              let running () =
                Db_target.admin suite (fun admin ->
                    ok
                      (Pg.run admin
                         (S.find ~params:S.text ~row:S.int
                            "select count(*)::int from pg_stat_activity where \
                             query = $1")
                         sleeping))
              in
              (* Cancelled once the server runs it, so a cancel request has
                 something to stop. *)
              let rec until_running () =
                if running () = 0 then (
                  Eio.Fiber.yield ();
                  until_running ())
              in
              Eio.Fiber.first
                (fun () -> ignore (Pg.exec_raw db sleeping : (unit, _) result))
                until_running;
              Alcotest.(check int) "one cancel request" 1 (!connections - made))))

(* A transaction inside another on one connection would have its COMMIT
   end the outer one too, which Postgres only warns about: it is refused
   before it begins, and the outer one goes on whole. *)
let test_a_transaction_inside_another_is_refused suite () =
  on_db suite [ "create table t (n int)" ] (fun db ->
      let inner = ref None in
      (match
         T.within db (fun db ->
             ok (insert db 1);
             inner := Some (T.within db (fun db -> insert db 2));
             insert db 3)
       with
      | Ok () -> ()
      | Error _ -> Alcotest.fail "the outer transaction failed");
      (match !inner with
      | Some (Error (`Not_committed _)) -> ()
      | Some (Ok ()) -> Alcotest.fail "the inner transaction ran"
      | Some (Error _) | None ->
          Alcotest.fail "the inner transaction was not refused");
      Alcotest.(check int)
        "the outer one's rows, and only those" 2 (committed db))

(* A connection the server dropped is made again before the transaction
   begins, the one point where starting again loses nothing. *)
let test_a_dropped_connection_is_revived_before_begin suite () =
  on_db suite [ "create table t (n int)" ] (fun db ->
      let pid =
        ok
          (Pg.run db
             (S.find ~params:S.unit ~row:S.int "select pg_backend_pid()")
             ())
      in
      Db_target.admin suite (fun admin ->
          ignore
            (ok
               (Pg.run admin
                  (S.find ~params:S.int ~row:S.bool
                     "select pg_terminate_backend($1)")
                  pid)
              : bool));
      (match T.within db (fun db -> insert db 1) with
      | Ok () -> ()
      | Error (#S.error as e) ->
          Alcotest.failf "refused: %s" (S.error_to_string e)
      | Error (`Not_committed m) -> Alcotest.failf "not committed: %s" m);
      Alcotest.(check int) "the write landed" 1 (committed db))

(* A rollback on a connection the server dropped fails, and the connection
   is made again by the next transaction. *)
let test_a_lost_rollback_is_revived suite () =
  on_db suite [ "create table t (n int)" ] (fun db ->
      let pid =
        ok
          (Pg.run db
             (S.find ~params:S.unit ~row:S.int "select pg_backend_pid()")
             ())
      in
      (match
         T.within db (fun db ->
             ok (insert db 1);
             Db_target.admin suite (fun admin ->
                 ignore
                   (ok
                      (Pg.run admin
                         (S.find ~params:S.int ~row:S.bool
                            "select pg_terminate_backend($1)")
                         pid)
                     : bool));
             Error (`Db "refused"))
       with
      | Error (`Db _) -> ()
      | Ok () -> Alcotest.fail "the refusal committed"
      | Error (#S.error as e) ->
          Alcotest.failf "unexpected: %s" (S.error_to_string e)
      | Error (`Not_committed m) -> Alcotest.failf "not committed: %s" m);
      (match T.within db (fun db -> insert db 2) with
      | Ok () -> ()
      | Error (#S.error as e) ->
          Alcotest.failf "refused: %s" (S.error_to_string e)
      | Error (`Not_committed m) -> Alcotest.failf "not committed: %s" m);
      Alcotest.(check int) "and made again" 1 (committed db))

(* A connection its owner closed is closed for good: a transaction on it is
   not committed, and runs nothing, rather than opening it again. *)
let test_a_closed_connection_stays_closed suite () =
  Db_target.with_postgres suite (fun target ->
      let db = Db_target.connect suite target in
      ok (Pg.exec_raw db "create table t (n int)");
      Pg.close db;
      (match Pg.revive db with
      | Error (`Connection `Closed) -> ()
      | Error (`Db _ | `Conflict _ | `Not_serializable _ | `Lost _ | `Unsent _)
      | Ok () ->
          Alcotest.fail "a closed connection revived");
      (match T.within db (fun db -> insert db 1) with
      | Error (`Not_committed m) ->
          Alcotest.(check bool) ("says why: " ^ m) true (contains m "closed")
      | Ok () -> Alcotest.fail "a closed connection committed"
      | Error (#S.error as e) ->
          Alcotest.failf "the work ran: %s" (S.error_to_string e));
      (match Pg.exec_raw db "select 1" with
      | Error (`Connection `Closed) -> ()
      | Error
          ((`Db _ | `Conflict _ | `Not_serializable _ | `Lost _ | `Unsent _) as
           e) ->
          Alcotest.failf "a closed connection, told as: %s"
            (S.error_to_string e)
      | Ok () -> Alcotest.fail "a closed connection was opened again");
      let other = Db_target.connect suite target in
      Fun.protect
        ~finally:(fun () -> Pg.close other)
        (fun () -> Alcotest.(check int) "nothing written" 0 (committed other)))

(* A connection that cannot be made again says why: here its database is
   gone, and the transaction that asked is not committed for that reason. *)
let test_a_revival_that_fails_says_why suite () =
  Db_target.with_postgres suite (fun target ->
      let db = Db_target.connect suite target in
      let name = (target : Pg.Conninfo.t).database in
      Db_target.admin suite (fun admin ->
          Db_target.exec admin
            (Printf.sprintf "drop database %s with (force)" name));
      ignore (Pg.exec_raw db "select 1" : (unit, S.error) result);
      (match Pg.revive db with
      | Error (`Db m) ->
          Alcotest.(check bool)
            ("the server's reason: " ^ m)
            true
            (contains m "does not exist")
      | Error
          ( `Conflict _ | `Not_serializable _
          | `Connection `Closed
          | `Lost _ | `Unsent _ )
      | Ok () ->
          Alcotest.fail "a connection to no database revived");
      match T.within db (fun db -> insert db 1) with
      | Error (`Not_committed m) ->
          Alcotest.(check bool)
            ("the transaction's: " ^ m)
            true
            (contains m "does not exist")
      | Ok () -> Alcotest.fail "committed to no database"
      | Error (#S.error as e) ->
          Alcotest.failf "the work ran: %s" (S.error_to_string e))

(* A connection that cannot be made again because nothing answers -- here
   the proxy it was made through is gone -- never sent the work, and says
   so: a revive is [`Unsent], and so is a transaction that needed one. *)
let test_a_revival_that_reaches_nothing_is_unsent suite () =
  Db_target.with_postgres suite (fun target ->
      let db =
        with_counting_proxy suite target (fun through _ ->
            Db_target.connect suite through)
      in
      Fun.protect
        ~finally:(fun () -> Pg.close db)
        (fun () ->
          ignore (Pg.exec_raw db "select 1" : (unit, S.error) result);
          (match Pg.revive db with
          | Error (`Unsent _) -> ()
          | Error e ->
              Alcotest.failf "a revival that reached nothing, told as: %s"
                (S.error_to_string e)
          | Ok () -> Alcotest.fail "a connection to nothing revived");
          match T.within db (fun db -> insert db 1) with
          | Error (`Unsent _) -> ()
          | Error e ->
              Alcotest.failf "a transaction on nothing, told as: %s"
                (Pg.error_to_string e)
          | Ok () -> Alcotest.fail "committed to nothing"))

(* A connection lost inside a transaction last heard it was in one; the
   next transaction revives it rather than refusing it as nested. *)
let test_a_connection_lost_inside_a_transaction_is_revived suite () =
  on_db suite [ "create table t (n int)" ] (fun db ->
      let lost =
        T.within db (fun db ->
            let pid =
              ok
                (Pg.run db
                   (S.find ~params:S.unit ~row:S.int "select pg_backend_pid()")
                   ())
            in
            Db_target.admin suite (fun admin ->
                ignore
                  (ok
                     (Pg.run admin
                        (S.find ~params:S.int ~row:S.bool
                           "select pg_terminate_backend($1)")
                        pid)
                    : bool));
            insert db 1)
      in
      (match lost with
      | Error _ -> ()
      | Ok () -> Alcotest.fail "a write on a lost connection succeeded");
      (match T.within db (fun db -> insert db 2) with
      | Ok () -> ()
      | Error (#S.error as e) ->
          Alcotest.failf "refused: %s" (S.error_to_string e)
      | Error (`Not_committed m) -> Alcotest.failf "not committed: %s" m);
      Alcotest.(check int) "the second write landed" 1 (committed db))

(* A proxy between a client and the server that passes everything until a
   [COMMIT] has gone by, then lets the server answer it and hangs up on the
   client without passing the answer on: a COMMIT the server ran, and whose
   answer the client never read. *)
let with_commit_cut suite (c : Pg.Conninfo.t) f =
  let sw = Db_target.sw suite and net = Db_target.net suite in
  let addresses =
    match c.hosts with
    | { host = Tcp host; port; _ } :: _ ->
        Eio.Net.getaddrinfo_stream net host ~service:(string_of_int port)
    | _ -> Alcotest.fail "the test server is not on TCP"
  in
  let listening =
    Eio.Net.listen ~sw ~backlog:1 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listening with
    | `Tcp (_, port) -> port
    | `Unix _ -> Alcotest.fail "the proxy is not on TCP"
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Switch.run (fun sw ->
          let client, _ = Eio.Net.accept ~sw listening in
          (* Each address in turn, as the driver tries them: [localhost] may
             name an address the server does not listen on. *)
          let server =
            match
              List.find_map
                (fun address ->
                  match Eio.Net.connect ~sw net address with
                  | flow -> Some flow
                  | exception Eio.Io _ -> None)
                addresses
            with
            | Some flow -> flow
            | None -> Alcotest.fail "the proxy reaches no address of the server"
          in
          let cut = ref false in
          let buffer () = Cstruct.create 65536 in
          let rec to_server b =
            let n = Eio.Flow.single_read client b in
            let chunk = Cstruct.sub b 0 n in
            Eio.Flow.write server [ chunk ];
            if contains (Cstruct.to_string chunk) "commit" then cut := true;
            to_server b
          and to_client b =
            let n = Eio.Flow.single_read server b in
            if !cut then Eio.Flow.shutdown client `All
            else (
              Eio.Flow.write client [ Cstruct.sub b 0 n ];
              to_client b)
          in
          (try
             Eio.Fiber.first
               (fun () -> to_server (buffer ()))
               (fun () -> to_client (buffer ()))
           with End_of_file | Eio.Io _ -> ());
          `Stop_daemon));
  (* [to_url] always writes a query, where a later key wins over the URL's
     host and an empty [hostaddr] unsets it. *)
  f
    (Db_target.conninfo
       (Printf.sprintf "%s&host=127.0.0.1&hostaddr=&port=%d"
          (Pg.Conninfo.to_url c) port))

(* A COMMIT the server ran and whose answer was lost may have committed,
   and the transaction says so, where [`Not_committed] would be false. *)
let test_a_lost_commit_is_lost suite () =
  Db_target.with_postgres suite (fun target ->
      let setup = Db_target.connect suite target in
      ok (Pg.exec_raw setup "create table t (n int)");
      with_commit_cut suite target (fun url ->
          let db = Db_target.connect suite url in
          (match T.within db (fun db -> insert db 1) with
          | Error (`Lost _) -> ()
          | Error (`Not_committed m | `Not_serializable m | `Db m) ->
              Alcotest.failf "a lost commit, told as: %s" m
          | Error ((`Conflict _ | `Connection `Closed | `Unsent _) as e) ->
              Alcotest.failf "a lost commit, told as: %s" (S.error_to_string e)
          | Ok () -> Alcotest.fail "a commit whose answer was lost answered Ok");
          Pg.close db);
      Alcotest.(check int) "the server committed it" 1 (committed setup);
      Pg.close setup)

(* A COMMIT can fail on its own: a deferred constraint is checked there.
   A unique key refusing a duplicate at COMMIT is the conflict the same
   insert is when checked at once, naming its constraint: the server
   refused it, so the transaction is known rolled back. The work's Ok must
   not survive it, because nothing it wrote did. *)
let test_a_deferred_violation_is_a_conflict suite () =
  on_db suite
    [
      "create table t (n int, constraint u unique (n) deferrable initially \
       deferred)";
      "insert into t values (1)";
    ] (fun db ->
      let inserted = ref false in
      let work db =
        let* () = insert db 1 in
        inserted := true;
        Ok ()
      in
      (match T.within db work with
      | Error (`Conflict name) ->
          Alcotest.(check (option string)) "its constraint" (Some "u") name
      | Error (`Not_committed m | `Db m | `Not_serializable m) ->
          Alcotest.failf "not a conflict: %s" m
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok () -> Alcotest.fail "a failed commit answered success");
      Alcotest.(check bool) "the insert itself was let through" true !inserted;
      Alcotest.(check int) "nothing was kept" 1 (committed db))

(* A COMMIT refused for anything but a conflict -- a deferred trigger that
   raises -- is not committed. *)
let test_a_failed_commit_is_not_committed suite () =
  on_db suite
    [
      "create table t (n int)";
      "create function refuse() returns trigger language plpgsql as $$ begin \
       raise exception 'refused'; end $$";
      "create constraint trigger at_commit after insert on t deferrable \
       initially deferred for each row execute function refuse()";
    ] (fun db ->
      (match T.within db (fun db -> insert db 1) with
      | Error (`Not_committed _) -> ()
      | Error (`Conflict _ | `Db _ | `Not_serializable _) ->
          Alcotest.fail "the insert itself was refused"
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok () -> Alcotest.fail "a failed commit answered success");
      Alcotest.(check int) "nothing was kept" 0 (committed db))

(* Postgres rolls an aborted transaction back without an error, so work
   that swallowed the failed statement would otherwise answer success. *)
let test_ok_from_an_aborted_transaction_is_not_committed suite () =
  on_db suite
    [ "create table t (n int primary key)"; "insert into t values (1)" ]
    (fun db ->
      match
        T.within db (fun db ->
            ignore
              (Pg.run db (S.exec ~params:S.int "insert into t values ($1)") 1
                : (unit, S.error) result);
            Ok ())
      with
      | Error (`Not_committed _) -> ()
      | Error (`Not_serializable m | `Lost (_, m) | `Unsent (_, m)) ->
          Alcotest.failf "not the commit's: %s" m
      | Error (`Conflict _) -> Alcotest.fail "not the commit's: a conflict"
      | Ok () -> Alcotest.fail "a swallowed failure answered success")

(* The warnings logged while [f] runs. *)
let warnings f =
  let lines = ref [] in
  let report _src level ~over k msgf =
    msgf (fun ?header:_ ?tags:_ fmt ->
        Format.kasprintf
          (fun s ->
            (match level with
            | Logs.Warning -> lines := s :: !lines
            | Logs.App | Logs.Error | Logs.Info | Logs.Debug -> ());
            over ();
            k ())
          fmt)
  in
  let reporter = Logs.reporter () and level = Logs.level () in
  Logs.set_reporter { Logs.report };
  Logs.set_level (Some Logs.Warning);
  Fun.protect
    ~finally:(fun () ->
      Logs.set_reporter reporter;
      Logs.set_level level)
    f;
  List.rev !lines

(* ...while the same failure RETURNED is the work's own answer: a race lost
   to a unique index is a refusal, not a transaction gone wrong -- and a
   refusal that asked to keep its write is told it was not kept. *)
let test_a_returned_failure_is_the_works_answer suite () =
  on_db suite
    [ "create table t (n int primary key)"; "insert into t values (1)" ]
    (fun db ->
      let said =
        warnings (fun () ->
            match T.within ~keep:(fun _ -> true) db (fun db -> insert db 1) with
            | Error (`Conflict _) -> ()
            | Error (`Db m | `Not_serializable m) ->
                Alcotest.failf "not a conflict: %s" m
            | Error (`Not_committed m) -> Alcotest.failf "not the work's: %s" m
            | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
                Alcotest.failf "the connection failed: %s" (S.error_to_string e)
            | Ok () -> Alcotest.fail "the duplicate was accepted")
      in
      Alcotest.(check bool)
        "the rollback is said" true
        (List.exists
           (fun l ->
             String.length l >= 10
             && String.equal (String.sub l 0 10) "a refusal ")
           said))

(* A refusal keeps nothing unless the work says it keeps what it wrote. *)
let test_a_refusal_rolls_back_unless_it_says suite () =
  on_db suite [ "create table t (n int)" ] (fun db ->
      let refuse ?keep () =
        match
          T.within ?keep db (fun db ->
              Result.bind (insert db 1) (fun () -> Error `No))
        with
        | Error `No -> ()
        | Error (`Conflict _ | `Db _ | `Not_serializable _ | `Not_committed _)
          ->
            Alcotest.fail "not the refusal"
        | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
            Alcotest.failf "the connection failed: %s" (S.error_to_string e)
        | Ok () -> Alcotest.fail "not refused"
      in
      refuse ();
      Alcotest.(check int) "rolled back" 0 (committed db);
      refuse ~keep:(function `Conflict _ -> true | _ -> false) ();
      Alcotest.(check int) "another refusal kept: not this one" 0 (committed db);
      refuse ~keep:(function `No -> true | _ -> false) ();
      Alcotest.(check int) "said to keep it: kept" 1 (committed db))

(* A transaction's answer, which the test expects to have landed. *)
let landed = function
  | Ok v -> v
  | Error (#S.error as e) -> Alcotest.fail (S.error_to_string e)
  | Error (`Not_committed m) -> Alcotest.failf "not committed: %s" m

(* The level a transaction begins at is the one it was given, and the
   database's own default when none was. *)
(* An observer is handed each statement's text -- a transaction's [begin]
   and [commit] among them, and never a value -- and answers what the
   statement did; a pool hands its observer to every connection it lends. *)
let test_an_observer_sees_every_statement suite () =
  Db_target.with_postgres suite (fun target ->
      let seen = ref [] in
      let observe =
        {
          Pg.around =
            (fun sql run ->
              seen := sql :: !seen;
              run ());
        }
      in
      let length db =
        Pg.run db
          (S.find ~params:S.text ~row:S.int "select length($1)::int")
          "hunter2"
      in
      let db =
        ok
          (Pg.connect ~sw:(Db_target.sw suite) ~net:(Db_target.net suite)
             ~mono_clock:(Db_target.mono suite) ~observe target)
      in
      Fun.protect
        ~finally:(fun () -> Pg.close db)
        (fun () ->
          Alcotest.(check int)
            "what the statement answered" 7
            (landed (T.within db length)));
      Alcotest.(check (list string))
        "every statement, by its text"
        [ "begin"; "select length($1)::int"; "commit" ]
        (List.rev !seen);
      seen := [];
      let pool =
        ok
          (Pg.Pool.create ~sw:(Db_target.sw suite) ~net:(Db_target.net suite)
             ~mono_clock:(Db_target.mono suite) ~size:1 ~observe target)
      in
      Fun.protect
        ~finally:(fun () -> Pg.Pool.close pool)
        (fun () ->
          match Pg.Pool.use pool length with
          | Ok (Ok 7) -> ()
          | Ok _ | Error _ -> Alcotest.fail "the pool's statement");
      Alcotest.(check (list string))
        "and a pool's connections"
        [ "select length($1)::int" ]
        !seen)

let test_a_transaction_begins_at_its_level suite () =
  on_db suite [] (fun db ->
      let level ?isolation () =
        landed
          (T.within ?isolation db (fun db ->
               Pg.run db
                 (S.find ~params:S.unit ~row:S.text "show transaction_isolation")
                 ()))
      in
      Alcotest.(check string) "unless given" "read committed" (level ());
      Alcotest.(check string)
        "repeatable read" "repeatable read"
        (level ~isolation:T.Repeatable_read ());
      Alcotest.(check string)
        "serializable" "serializable"
        (level ~isolation:T.Serializable ()))

(* A statement Postgres could not order with a concurrent one -- 40001, and
   a deadlock, 40P01 -- is its own failure, because running the transaction
   again may get past it and nothing else here may. *)
let test_a_serialization_failure_is_its_own suite () =
  on_db suite [] (fun db ->
      List.iter
        (fun code ->
          match
            Pg.exec_raw db
              (Printf.sprintf
                 "do $$ begin raise exception using errcode = '%s'; end $$" code)
          with
          | Error (`Not_serializable _) -> ()
          | Error (`Conflict _ | `Db _) -> Alcotest.failf "%s: not its own" code
          | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
              Alcotest.failf "the connection failed: %s" (S.error_to_string e)
          | Ok () -> Alcotest.failf "%s: nothing was raised" code)
        [ "40001"; "40P01" ])

(* [flaky ()] refuses as not serializable the first [n] times it is called
   in the database's life -- a sequence is not rolled back -- and then
   writes a row. *)
let flaky_setup n =
  [
    "create table t (n int)";
    "create sequence tries";
    Printf.sprintf
      "create function flaky() returns void language plpgsql as $$ begin if \
       nextval('tries') <= %d then raise exception using errcode = '40001'; \
       end if; insert into t values (1); end $$"
      n;
  ]

let tries db =
  ok
    (Pg.run db
       (S.find ~params:S.unit ~row:S.int "select last_value::int from tries")
       ())

let flaky db = Pg.exec_raw db "select flaky()"

(* Retried, the whole transaction runs again and lands once; not retried,
   or retried too few times, the failure is the answer and nothing lands. *)
let test_retries_run_the_transaction_again suite () =
  on_db suite (flaky_setup 2) (fun db ->
      (match T.within db flaky with
      | Error (`Not_serializable _) -> ()
      | Error (`Conflict _ | `Db _ | `Not_committed _) ->
          Alcotest.fail "not the serialization failure"
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok () -> Alcotest.fail "the first attempt landed");
      Alcotest.(check int) "unless asked, once" 1 (tries db);
      landed (T.within ~retries:3 db flaky);
      Alcotest.(check int) "then until it lands" 3 (tries db);
      Alcotest.(check int) "and it lands once" 1 (committed db))

(* A COMMIT can find the transaction not serializable as well -- here a
   deferred trigger that refuses the first time -- and that is the same
   failure, retried the same way, never [`Not_committed]. *)
let test_a_commit_not_serializable_is_retried suite () =
  on_db suite
    [
      "create table t (n int)";
      "create sequence tries";
      "create function refuse_once() returns trigger language plpgsql as $$ \
       begin if nextval('tries') <= 1 then raise exception using errcode = \
       '40001'; end if; return null; end $$";
      "create constraint trigger at_commit after insert on t deferrable \
       initially deferred for each row execute function refuse_once()";
    ] (fun db ->
      let add db = insert db 1 in
      (match T.within db add with
      | Error (`Not_serializable _) -> ()
      | Error (`Not_committed m) -> Alcotest.failf "said not committed: %s" m
      | Error (`Conflict _ | `Db _) -> Alcotest.fail "the insert was refused"
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok () -> Alcotest.fail "a refused commit answered success");
      Alcotest.(check int) "nothing kept" 0 (committed db);
      landed (T.within ~retries:1 db add);
      Alcotest.(check int) "run again, it lands" 1 (committed db))

(* A refusal kept by [keep] commits like an [Ok], so its COMMIT refused as
   not serializable is retried like one, and the refusal kept once it
   lands. *)
let test_a_kept_refusal_not_serializable_is_retried suite () =
  on_db suite
    [
      "create table t (n int)";
      "create sequence tries";
      "create function refuse_once() returns trigger language plpgsql as $$ \
       begin if nextval('tries') <= 1 then raise exception using errcode = \
       '40001'; end if; return null; end $$";
      "create constraint trigger at_commit after insert on t deferrable \
       initially deferred for each row execute function refuse_once()";
    ] (fun db ->
      let counted db =
        Result.bind (insert db 1) (fun () -> Error `Wrong_code)
      in
      let keep = function `Wrong_code -> true | _ -> false in
      (match T.within ~keep ~retries:1 db counted with
      | Error `Wrong_code -> ()
      | Error (`Not_serializable _) -> Alcotest.fail "not run again"
      | Error (`Not_committed m) -> Alcotest.failf "said not committed: %s" m
      | Error (`Conflict _ | `Db _) -> Alcotest.fail "the insert was refused"
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok () -> Alcotest.fail "a refusal answered success");
      Alcotest.(check int) "its write kept, once" 1 (committed db))

(* How many values a statement asks for is the database's to check: a
   shape that binds a number the statement does not ask for is refused by
   the server, and nothing runs. *)
let test_a_count_that_disagrees_is_refused_by_the_server suite () =
  on_db suite [] (fun db ->
      Alcotest.(check bool)
        "two parameters for one" true
        (match
           Pg.run db
             (S.find_opt ~params:S.(t2 int int) ~row:S.int "select $1::int")
             (1, 2)
         with
        | Error (`Db _) -> true
        | Error
            ( `Conflict _ | `Not_serializable _
            | `Connection `Closed
            | `Lost _ | `Unsent _ )
        | Ok _ ->
            false);
      Alcotest.(check bool)
        "none for one" true
        (match
           Pg.run db (S.find_opt ~params:S.unit ~row:S.int "select $1::int") ()
         with
        | Error (`Db _) -> true
        | Error
            ( `Conflict _ | `Not_serializable _
            | `Connection `Closed
            | `Lost _ | `Unsent _ )
        | Ok _ ->
            false))

(* A NULL is not empty text: text refuses one like every other scalar,
   and a column that may hold one is [opt]'s. *)
let test_a_null_is_not_empty_text suite () =
  on_db suite [ "create table n (a text)"; "insert into n values (null)" ]
    (fun db ->
      (match
         Pg.run db (S.find_opt ~params:S.unit ~row:S.text "select a from n") ()
       with
      | Error (`Db m | `Not_serializable m) ->
          Alcotest.(check bool) "said as NULL" true (contains m "NULL")
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok _ | Error (`Conflict _) -> Alcotest.fail "a NULL read as text");
      Alcotest.(check (option (option string)))
        "and as None where it may be one" (Some None)
        (ok
           (Pg.run db
              (S.find_opt ~params:S.unit ~row:S.(opt text) "select a from n")
              ())))

(* A shape wider than the result is the caller's error, said as one rather
   than raised by the binding. *)
let test_a_shape_wider_than_the_result suite () =
  on_db suite [] (fun db ->
      match
        Pg.run db (S.find_opt ~params:S.unit ~row:S.(t2 int int) "select 1") ()
      with
      | Error (`Db m | `Not_serializable m) ->
          Alcotest.(check bool)
            "the column it lacks" true (contains m "column 2")
      | Error ((`Connection `Closed | `Lost _ | `Unsent _) as e) ->
          Alcotest.failf "the connection failed: %s" (S.error_to_string e)
      | Ok _ | Error (`Conflict _) -> Alcotest.fail "decoded a column not there")

(* A shape narrower than the result is refused as a wider one is, since a
   column read by nobody is a query and a shape that disagree, as [verify]
   says of it. *)
let test_a_shape_narrower_than_the_result suite () =
  on_db suite [] (fun db ->
      let refused what = function
        | Error (`Db m) ->
            Alcotest.(check bool)
              (what ^ ", the columns counted: " ^ m)
              true (contains m "2 columns")
        | Error e ->
            Alcotest.failf "%s: not the shape's: %s" what (S.error_to_string e)
        | Ok _ -> Alcotest.failf "%s: decoded, a column left over" what
      in
      refused "find"
        (Pg.run db (S.find ~params:S.unit ~row:S.int "select 1, 2") ());
      refused "list"
        (Pg.run db (S.list ~params:S.unit ~row:S.int "select 1, 2") ());
      refused "an option over the row"
        (Pg.run db
           (S.find ~params:S.unit ~row:S.(opt int) "select null::int, 2")
           ()))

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
      Alcotest.run ~and_exit:false "rowtype"
        [
          ( "shapes",
            [
              Alcotest.test_case "arity" `Quick test_arity;
              Alcotest.test_case "map" `Quick (test_map_record suite);
            ] );
          ( "roundtrip",
            [
              Alcotest.test_case "t4 with option" `Quick
                (test_roundtrip_t4 suite);
              Alcotest.test_case "an instant" `Quick
                (test_an_instant_round_trips suite);
              Alcotest.test_case "a uuid and JSON" `Quick
                (test_uuid_and_json_round_trip suite);
              Alcotest.test_case "bytes" `Quick (test_bytes_round_trip suite);
              Alcotest.test_case "arrays" `Quick (test_arrays_round_trip suite);
              Alcotest.test_case "an array is a parameter" `Quick
                (test_an_array_is_a_parameter suite);
              Alcotest.test_case "an element of two columns is refused" `Quick
                (test_an_element_of_two_columns_is_refused suite);
              Alcotest.test_case "arrays are checked by their elements" `Quick
                (test_arrays_are_checked_by_their_elements suite);
              Alcotest.test_case "statements are checked against the database"
                `Quick
                (test_statements_are_checked_against_the_database suite);
              Alcotest.test_case "NULL as None" `Quick (test_option_null suite);
              Alcotest.test_case "find_opt" `Quick (test_find_opt suite);
              Alcotest.test_case "a whole double reads as a float" `Quick
                (test_a_whole_double_reads_as_a_float suite);
              Alcotest.test_case "run_many is all or nothing" `Quick
                (test_run_many_is_all_or_nothing suite);
              Alcotest.test_case "exec_count counts rows" `Quick
                (test_exec_count_counts_rows suite);
            ] );
          ( "placeholders",
            [
              Alcotest.test_case "order is preserved" `Quick
                (test_placeholder_order suite);
              Alcotest.test_case "a parameter used twice" `Quick
                (test_a_parameter_used_twice suite);
              Alcotest.test_case "a ? is Postgres's" `Quick
                (test_a_question_mark_is_postgres_s suite);
              Alcotest.test_case
                "a count that disagrees is refused by the server" `Quick
                (test_a_count_that_disagrees_is_refused_by_the_server suite);
            ] );
          ( "transactions",
            [
              Alcotest.test_case "a deferred violation is a conflict" `Quick
                (test_a_deferred_violation_is_a_conflict suite);
              Alcotest.test_case "a failed commit is not committed" `Quick
                (test_a_failed_commit_is_not_committed suite);
              Alcotest.test_case "a lost commit is lost" `Quick
                (test_a_lost_commit_is_lost suite);
              Alcotest.test_case "a caller names the transaction's failures"
                `Quick
                (test_a_caller_names_the_transactions_failures suite);
              Alcotest.test_case
                "Ok from an aborted transaction is not committed" `Quick
                (test_ok_from_an_aborted_transaction_is_not_committed suite);
              Alcotest.test_case "a returned failure is the work's answer"
                `Quick
                (test_a_returned_failure_is_the_works_answer suite);
              Alcotest.test_case "a refusal rolls back unless it says" `Quick
                (test_a_refusal_rolls_back_unless_it_says suite);
              Alcotest.test_case "a transaction begins at its level" `Quick
                (test_a_transaction_begins_at_its_level suite);
              Alcotest.test_case "a cancelled transaction keeps nothing" `Quick
                (test_a_cancelled_transaction_keeps_nothing suite);
              Alcotest.test_case
                "a transaction cancelled between statements ends" `Quick
                (test_a_transaction_cancelled_between_statements_ends suite);
              Alcotest.test_case "a cancelled statement stops at the server"
                `Quick
                (test_a_cancelled_statement_stops_at_the_server suite);
              Alcotest.test_case "a cancelled statement is cancelled once"
                `Quick
                (test_a_cancelled_statement_is_cancelled_once suite);
              Alcotest.test_case "a raise rolls back and passes" `Quick
                (test_a_raise_rolls_back_and_passes suite);
              Alcotest.test_case "a transaction inside another is refused"
                `Quick
                (test_a_transaction_inside_another_is_refused suite);
              Alcotest.test_case "a dropped connection is revived before begin"
                `Quick
                (test_a_dropped_connection_is_revived_before_begin suite);
              Alcotest.test_case "a lost rollback is revived" `Quick
                (test_a_lost_rollback_is_revived suite);
              Alcotest.test_case "a closed connection stays closed" `Quick
                (test_a_closed_connection_stays_closed suite);
              Alcotest.test_case "a revival that fails says why" `Quick
                (test_a_revival_that_fails_says_why suite);
              Alcotest.test_case "a revival that reaches nothing is unsent"
                `Quick
                (test_a_revival_that_reaches_nothing_is_unsent suite);
              Alcotest.test_case "a connection lost in a transaction is revived"
                `Quick
                (test_a_connection_lost_inside_a_transaction_is_revived suite);
              Alcotest.test_case "an observer sees every statement" `Quick
                (test_an_observer_sees_every_statement suite);
              Alcotest.test_case "a serialization failure is its own" `Quick
                (test_a_serialization_failure_is_its_own suite);
              Alcotest.test_case "retries run the transaction again" `Quick
                (test_retries_run_the_transaction_again suite);
              Alcotest.test_case "a commit not serializable is retried" `Quick
                (test_a_commit_not_serializable_is_retried suite);
              Alcotest.test_case "a kept refusal not serializable is retried"
                `Quick
                (test_a_kept_refusal_not_serializable_is_retried suite);
            ] );
          ( "connections",
            [
              Alcotest.test_case "parameters reach the session, but the styles"
                `Quick
                (test_parameters_reach_the_session_but_the_styles suite);
            ] );
          ( "errors",
            [
              Alcotest.test_case "a lost connection is an error" `Quick
                (test_a_lost_connection_is_an_error suite);
              Alcotest.test_case "conflict is distinct" `Quick
                (test_conflict_is_distinct suite);
              Alcotest.test_case "conflict through returning" `Quick
                (test_conflict_through_returning suite);
              Alcotest.test_case "a conflict names its constraint" `Quick
                (test_a_conflict_names_its_constraint suite);
              Alcotest.test_case "a conflict is about other rows" `Quick
                (test_a_conflict_is_about_other_rows suite);
              Alcotest.test_case "find is exactly one row" `Quick
                (test_find_is_exactly_one_row suite);
              Alcotest.test_case "a fold is run without the list" `Quick
                (test_fold_is_run_without_the_list suite);
              Alcotest.test_case "a raise from a fold closes the connection"
                `Quick
                (test_a_raise_from_a_fold_closes_the_connection suite);
              Alcotest.test_case "a fold stops at a row it cannot read" `Quick
                (test_a_fold_stops_at_a_row_it_cannot_read suite);
              Alcotest.test_case "type mismatch" `Quick
                (test_type_mismatch_reported suite);
              Alcotest.test_case "an unreadable value" `Quick
                (test_parse_refuses_what_it_cannot_read suite);
              Alcotest.test_case "a NULL is not empty text" `Quick
                (test_a_null_is_not_empty_text suite);
              Alcotest.test_case "a shape wider than the result" `Quick
                (test_a_shape_wider_than_the_result suite);
              Alcotest.test_case "a shape narrower than the result" `Quick
                (test_a_shape_narrower_than_the_result suite);
            ] );
        ]
