Protocol used when running the compiler in server mode (`rfsmc -server_mode -socket_port <port> [-verbose]`).
This mode is used by the [Grasp](https://github.com/jserot/grasp) GUI application.

# Connection

- The server listens on `127.0.0.1:<port>` (TCP). When ready, it prints `rfsm server: listening on 127.0.0.1:<port>` on
  its standard output (the client should wait for this line before connecting).
- It accepts a single client and terminates when this client sends a `close` request or closes the connection.
- Each request and each response is a JSON object written on a single line (terminated by `\n`). Requests are
  processed in sequence : each request gets exactly one response (except `close`, which gets none).
- The options given on the command line of the server (`-lib`, for ex.) apply to all the compilations. The options
  given in a `compile` request only apply to this compilation.

# Requests and responses

## Version

- REQUEST: `{"kind":"version"}`
- RESPONSE: `{"kind":"version","version":"<version>"}`

## Checking a program fragment

- REQUEST: `{"kind":"check","fragment":<fragment>}`
  where
  - `<fragment>` := `{"inps":<iovs>,"outps":<iovs>,"vars":<iovs>,"obj":"<fragment_obj>"}`
  - `<iovs>` := `[<iov>,...,<iov>]`
  - `<iov>` := `{"id":"<ident>","type":"<type_expr>"}`, where `<type_expr>` is any type expression of the guest
    language (`event`, `bool`, `int`, `int<8>`, `int<0:9>`, ...)
  - `<fragment_obj>` is one of
    - `guard <expr>` (ex: `guard x>1`)
    - `action <lhs>:=<expr>` (ex: `action c:=c+1`)
    - `sval <output>=<const>` (state valuation, ex: `sval o=1`)
- RESPONSE:
  - `{"kind":"checked","result":true,"rds":[<idents>],"wrs":[<idents>]}` : the fragment is correct; `rds` (resp.
    `wrs`) lists the symbols it reads (resp. writes)
  - `{"kind":"checked","result":false,"message":"<message>"}` : the fragment is incorrect (syntax or typing error,
    undefined symbol, ...); the message does not give the location of the error
- Example:
  - REQUEST: `{"kind":"check","fragment":{"inps":[{"id":"h","type":"event"},{"id":"n","type":"int<8>"}],"outps":[],"vars":[{"id":"c","type":"int<16>"}],"obj":"action c:=n::int<16>"}}`
  - RESPONSE: `{"kind":"checked","result":true,"rds":["n"],"wrs":["c"]}`

A `scan` request (`{"kind":"scan","fragment":<fragment>}`) is also accepted : it is similar to `check` but does not
type the fragment.

## Compiling a program

- REQUEST: `{"kind":"compile","args":[<arg>,...,<arg>]}`, where the arguments are those of the command-line
  compiler (options and source files), for ex. `["-sim","-main","main","-target_dir","/tmp/sim","/tmp/main.fsm"]`.
  Without target option (`-sim`, `-vhdl`, ...), the program is only checked (parsed, typed and elaborated).
- RESPONSE:
  - `{"kind":"compiled","result":true,"files":[<files>]}` : the compilation succeeded; `files` lists the generated
    files
  - `{"kind":"compiled","result":false,"message":"<message>"}` : the compilation failed; the message is the one
    printed by the command-line compiler, including the location of the error, for ex.
    ```
    File "/tmp/main.fsm", line 6, characters 21-25:
    >  | A -> B on h with c:=n
    >                     ^^^^
    Typing error: cannot unify types int<16> and int<8>
    ```

## Closing

- REQUEST: `{"kind":"close"}`
- No response : the server terminates.

## Errors

An ill-formed or unknown request gets the response `{"kind":"error","message":"<message>"}`.
