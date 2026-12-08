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

The client fills the terminal. The bottom row always lists the keys for the current screen, and the row above it shows the latest result or error.

The server and clients use port 5000. On macOS, AirPlay Receiver usually holds that port and the server stops with `EADDRINUSE`. Choose another port by setting `WHEN3MEET_PORT` to the same number for the server and every client.

```sh
WHEN3MEET_PORT=5055 opam exec -- dune exec when3meet-server
WHEN3MEET_PORT=5055 opam exec -- dune exec when3meet-client
```

## 3. Try a shared calendar

1. In the first client, enter a name of your choice (for example, type **Mark**) and press **Enter**. Choose **Create a session**, name it `study`, leave the password blank and press **Enter**. Choose **Import my calendar** and enter `examples/weekly-lab.ics`.
2. In the second client, enter another name of your choice (for example **Maya**) and press **Enter**. Choose **Join a session** and enter `study`. Choose **Import my calendar** and enter `examples/maya.ics`.
3. In either client, choose **Show group availability**. Each cell shows how many people are free for that half hour. Press **n** or **p** to reach the week of 2026-12-06, then move the cursor with the arrow keys or a click to Monday 10:30. The line above the grid reports that nobody is free then.
4. Choose **Edit my busy times** to change your own week. Click or drag to switch cells between busy and free, change week with the left and right arrow keys, and press **Enter** to save or **Esc** to cancel.

Times are shown in UTC. Press **Esc** to leave a screen and **q** on the menu to quit. Press **Ctrl+C** in the server terminal to stop it and clear the sessions.

The earlier prompt-based client is still available with `when3meet-client --prompts`.

To run the tests, use `opam exec -- dune runtest`.
