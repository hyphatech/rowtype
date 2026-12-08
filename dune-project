(lang dune 3.18)
(name rowtype)

(implicit_transitive_deps false)

(generate_opam_files true)

(maintainers "Hypha Technologies Ltd <dev@hyphatech.io>")

(authors "Hypha Technologies Ltd")

(license MIT)

(maintenance_intent "(latest)")

(source
 (github hyphatech/rowtype))

(package
 (name rowtype)
 (synopsis "One value describes a query's parameters and rows, for any SQL database")
 (description
  "A query's parameters and rows described once, binding and decoding both, and run by a backend. Reads no SQL and links no database's library.")
 (depends
  (ocaml
   (>= 5.5))
  (ptime
   (>= 1.2.0))
  (uuidm
   (>= 0.9.10))
  (alcotest
   (and
    :with-test
    (>= 1.9.1)))
  (qcheck-core
   (and
    :with-test
    (>= 0.91)))
  (qcheck-alcotest
   (and
    :with-test
    (>= 0.91)))
  (odoc
   (and
    :with-dev-setup
    (>= 3.2.1)))
  (merlin
   (and
    :with-dev-setup
    (>= 5.6-504)))
  (ocaml-lsp-server
   (and
    :with-dev-setup
    (>= 1.25.0)))
  (ocamlformat
   (and
    :with-dev-setup
    (= 0.29.0)))
  (hypha-litany
   (and
    :with-dev-setup
    (>= 1.6.0)
    (< 2.0.0)))))

(package
 (name rowtype-postgres)
 (synopsis "The Postgres backend for rowtype, over postgres-eio")
 (description
  "Connections and a pool, notifications, transactions whose own failures are values, a load through one COPY, and a statement checked against the database without running it.")
 (depends
  (ocaml
   (>= 5.5))
  (rowtype
   (= :version))
  (postgres-eio
   (and (>= 0.5.0) (< 0.6.0)))
  (ptime
   (>= 1.2.0))
  (uuidm
   (>= 0.9.10))
  (eio
   (>= 1.5))
  (logs
   (>= 0.10.0))
  (mtime
   (>= 2.1.0))
  (eio_main
   (and
    :with-test
    (>= 1.5)))
  (alcotest
   (and
    :with-test
    (>= 1.9.1)))
  (qcheck-core
   (and
    :with-test
    (>= 0.91)))
  (cstruct
   (and
    :with-test
    (>= 6.3.0)))))

(package
 (name rowtype-test)
 (synopsis "A Postgres database a test run owns, in Podman or a server it is handed")
 (description
  "A server for a test run -- one it is handed, or one it starts in Podman and removes -- and a database of its own in it for each case, dropped after; a container a killed run left is removed by the next.")
 (depends
  (ocaml
   (>= 5.5))
  (rowtype
   (= :version))
  (rowtype-postgres
   (= :version))
  (eio
   (>= 1.5))
  (mtime
   (>= 2.1.0))
  (logs
   (>= 0.10.0))
  (eio_main
   (>= 1.5))
  (alcotest
   (and
    :with-test
    (>= 1.9.1)))))

(package
 (name rowtype-sqlite)
 (synopsis "The SQLite backend for rowtype, over the sqlite3 binding")
 (description
  "Connections to a database file or one in memory and a pool of them, each statement run on a system thread so the domain's other fibers go on, transactions whose own failures are values, a load through one prepared insert, and a statement checked against the database without running it.")
 (depends
  (ocaml
   (>= 5.5))
  (rowtype
   (= :version))
  (sqlite3
   (>= 5.4.2))
  (ptime
   (>= 1.2.0))
  (uuidm
   (>= 0.9.10))
  (eio
   (>= 1.5))
  (logs
   (>= 0.10.0))
  (mtime
   (>= 2.1.0))
  (eio_main
   (and
    :with-test
    (>= 1.5)))
  (alcotest
   (and
    :with-test
    (>= 1.9.1)))
  (qcheck-core
   (and
    :with-test
    (>= 0.91)))))

(package
 (name rowtype-migrate)
 (synopsis
  "Migrations for Postgres and SQLite: plain SQL files, forward only, and the command that applies them")
 (description
  "A directory of timestamped SQL files, applied in order by one process at a time, each in one transaction with the row that records it and a digest of its text, or on its own where the database refuses one; a schema dump that changes only when the schema does; and a history squashed into one baseline. The same files, record and command for every dialect, each built where its backend is installed: rowtype-migrate.postgres with rowtype-postgres, rowtype-migrate.sqlite with rowtype-sqlite.")
 (depends
  (ocaml
   (>= 5.5))
  (rowtype
   (= :version))
  (ptime
   (>= 1.2.0))
  (cmdliner
   (>= 2.1.1))
  (eio
   (>= 1.5))
  (mtime
   (>= 2.1.0))
  (eio_main
   (>= 1.5))
  (logs
   (>= 0.10.0))
  (alcotest
   (and
    :with-test
    (>= 1.9.1))))
 (depopts rowtype-postgres rowtype-sqlite)
 (conflicts
  (rowtype-postgres
   (<> :version))
  (rowtype-sqlite
   (<> :version))))
