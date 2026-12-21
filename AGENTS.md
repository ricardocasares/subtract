# AGENTS.md

Elm 0.19.3 `Browser.application` + Vite + elm-ts-interop + Tailwind v4 + TypeScript.

## Non-negotiables

These override everything else in this file:

1. **No flattery, no filler.** Start with the answer or the action.
2. **Disagree when you disagree.** If the user's premise is wrong, say so before doing the work.
3. **Never fabricate.** Read the file, run the command, or say you don't know instead of fabricating.
4. **Stop when confused.** If a task has two plausible interpretations and the code can't settle it, ask. Do not pick silently.
5. **Touch only what you must.** Every changed line traces directly to the request. No drive-by refactors, reformatting or comment edits.

## Before writing code

- State your plan in one or two sentences. For anything non-trivial, list the steps with a verification check for each.
- Read the files you will touch and the files that call them. Match the patterns you find there.
- State your assumptions. If two approaches have real tradeoffs, present both.

## Writing code

- Write the minimum code that solves the problem: no unrequested features, configurability or future extensibility.
- No abstractions for single-use code, and no extra layers, helper libraries or wrapper modules.
- Handle the failures that can actually happen, not impossible ones.
- Clean up what your change orphans. Mention other dead code, don't delete it.

## Verifying

- Turn the request into a check before coding. For a bug, first write a failing test that reproduces it.
- Never report "done" from a plausible-looking diff. Run the checks and read the whole output.
- Fix the cause, not the symptom or the test.
- For UI changes, look at the result in the browser.
- After two failed fixes for the same issue, stop and summarize what you learned.

## Commits

- Subject under 72 characters, body explains the why. No AI attribution.

## Tooling

- Use `bun` for everything.
- Use `elm make` right after editing a file to verify your changes compile.
- Format Elm after editing it: `bunx elm-format --yes src tests` (`--validate` instead of `--yes` only checks).
- Use `yes | elm[-test] install <pkg>` to install dependencies properly.
- `.githooks/pre-commit` formats the staged files (`bun fmt --staged`, `elm-format`) and runs `bunx elm-review`.
- Known `elm-review` errors live in `review/suppressed`. Fix new ones, don't suppress them.

## Style

- Shadowing is an error in Elm.
- Follow the `elm-patterns` skill.
- Use type design to avoid illegal states.
- Think about types first then write code.
- Never use wildcards when pattern matching.
- Never write comments, except for code markers.
- Use `Maybe.map` instead of `Nothing -> Nothing`.
- One word record field when possible (`scheme`, `theme`, `key`).
- Don't repeat the type name `Theme.toString` not `Theme.themeToString`.
- Related modules live together `src/<A>/<B>`, import `as` their last segment.
- Import qualified modules, no `exposing`, except: `Html`, `Html.Attributes` and `Html.Events`.

## Interop

- All ports are defined in `src/InteropDefinitions.elm`: `FromElm`, `ToElm`, `Flags`.
- `src/InteropPorts.elm` is maintained by hand (free elm-ts-interop CLI).
- `src/Main.elm.d.ts` is generated (`bun run interop`). Don't edit it.
- Message tags and string enums are PascalCase (`ReadLocalStorage`, `Dark`).
- TS handles every message in a single exhaustive `switch` in `src/main.ts`, no extra functions.
- Acquire/Use/Release resources (e.g. a `WebSocket`) live in Elm as an opaque `Json.Decode.Value`.
- A request from Elm always gets a reply: a `<Action>Ok` or `<Action>Err { key, error }`.
- Always handle errors, show an ElmCN toast UI when needed but do not spam user with toasts.
- Examples: `ReadLocalStorage { key } | ReadLocalStorageOk { key, value } | ReadLocalStorageErr { cause }`

## Learnings

- Learn from the user and update this document matching its style
