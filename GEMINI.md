# ft_turing

## Project Overview

`ft_turing` is a Turing machine simulator written in OCaml. It allows users to define their own Turing machines via JSON configuration files and run them against an input string to observe their execution. The simulator visualizes the state of the tape and the transitions applied at each step, running until the machine either halts or gets blocked.

**Main Technologies:**
*   **Language:** OCaml
*   **Build System:** Dune
*   **JSON Parsing:** `yojson`
*   **Testing Framework:** `alcotest`

**Architecture:**
*   `bin/main.ml`: The entry point for the CLI application. It handles argument parsing, loads the machine specification, and drives the execution loop.
    *   `lib/`: Core library containing the simulation logic.
    *   `machine.ml` / `machine.mli`: Core logic for Turing machine state transitions and execution.
    *   `tape.ml` / `tape.mli`: Implementation of the infinite tape and operations (read, write, move).
    *   `spec.ml` / `spec.mli`: Validated Turing machine specifications.
    *   `parser.ml` / `parser.mli`: Logic for loading and parsing JSON machine specifications.
    *   `raw.ml`: Raw type definitions matching the JSON schema.
    *   `result_ext.ml`: Utility extensions for `Result` monadic operations.
*   `res/`: Example Turing machine specifications in JSON format (e.g., `unary_add.json`, `unary_sub.json`).
*   `test/`: Unit tests for the various components of the simulator.

## Building and Running

Ensure you have OCaml and Dune installed.

**Build the project:**
```bash
dune build
```

**Run the simulator:**
The executable requires two positional arguments: the path to the JSON machine specification and the initial input string.
```bash
dune exec -- ft_turing <jsonfile> <input>
```
*Example:*
```bash
dune exec -- ft_turing res/unary_add.json "111+11="
```

**Run the tests:**
```bash
dune runtest
```

## Development Conventions

*   **Language & Tooling:** The project strictly uses OCaml and Dune. Standard library structures are used.
*   **Monadic Error Handling:** Expected to use the `Result` monad for error handling instead of exceptions, facilitated by custom operators in `Result_ext` (e.g., `let*`).
*   **Testing:** New features or fixes should be accompanied by tests written using the `alcotest` framework located in the `test/` directory.
*   **Code Formatting:** The project includes a `.ocamlformat` file. Use `dune build @fmt --auto-promote` or the `ocamlformat` tool to format the code to match existing conventions.
*   **Documentation:** Interfaces (`.mli` files) should be used to encapsulate module implementations and expose clear, documented API surfaces.
