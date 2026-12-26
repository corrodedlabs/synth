# Code style

Read this before writing code.

### Racket
- Naming: `+name+` constants, `*name*` mutable globals, `name?` predicates, `name->value` conversions
- 2-space indent; use `match` over nested `car`/`cdr`; use `case` for message dispatch
- Pure functions in `game.rkt`; mutation confined to server state modules
- Messages are plain lists and symbols (`` `(turn ,seat) ``). The only struct sent is `card`, a prefab

### TypeScript
- 2-space indent, semicolons, double quotes
- `const`/`let` only (no `var`); `import type` for type-only imports
- `noUnusedParameters: true` in tsconfig
- Scene objects scoped to scene builder; no global state

### Kotlin (`android/`)
- 4-space indent, lines of up to about 120 characters, trailing commas in lists over several lines
- `UPPER_CASE` for `const val`s and fixed tables, at the top of the file and `private` where they can be
- What needs no Android goes in `core`, with a test. A port of a website file says so in its first line; keep the two in step
- Test names are sentences: `` fun `decodes server cards`() ``

### C (`native/`)
- C17, 4-space indent, a function's `{` on a line of its own and every other `{` at the end of the line
- `snake_case` functions, with the module's name first where they are public (`table_tap`, `touch_log_event`);
  `static` for the rest. `PascalCase` types, `UPPER_CASE` constants
- `/* … */` comments. A header says what a function promises
- It builds with `-Wall -Wextra -Wshadow`: leave no warnings
