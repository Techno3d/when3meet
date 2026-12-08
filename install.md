# Install and run When3Meet

On macOS or Linux, open a terminal in the project folder containing `when3meet.opam`.

## 1. Install and build

If you already use an OCaml 5.3 or newer opam switch, go straight to the build commands. For a first-time setup, [install opam](https://opam.ocaml.org/doc/Install.html) and run

```sh
opam init --bare
opam switch create when3meet ocaml-base-compiler.5.3.0
```

Build the project once from the project folder.

```sh
opam install . --deps-only --with-test
opam exec -- dune build
```

## 2. Start the server and clients

In the first terminal, start the server and leave it running.

```sh
opam exec -- dune exec when3meet-server
```

Open another terminal in the same folder for each person. Start a client in each one.

```sh
opam exec -- dune exec when3meet-client
```

## 3. Try a shared calendar

1. In the first client, enter a name of your choice (for example, **Mark**). Choose **1** to create a room named `study` and leave the password blank. Choose **4** to import `examples/weekly-lab.ics`.
2. In the second client, enter a different name (for example, **Maya**). Choose **2** to join `study` with the blank password. Choose **4** to import `examples/maya.ics`.
3. In either client, choose **6** and enter `2026-12-07`. Both people are busy that Monday from 10:30 to 11:00 UTC.

Choose **3** to quit a client. Press **Ctrl+C** in the server terminal to stop it and clear the rooms.

To run the tests, use `opam exec -- dune runtest`.
