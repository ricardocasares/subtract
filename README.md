# subtract

[![Test](https://github.com/ricardocasares/subtract/actions/workflows/test.yml/badge.svg)](https://github.com/ricardocasares/subtract/actions/workflows/test.yml)

A WGSL shader editor that renders the shader behind the code, using WebGPU.

Live at <https://getsubtract.vercel.app/>. It needs a browser with WebGPU.

## Uniforms

Comments in the shader feed its uniforms and textures:

| Comment | Source |
| --- | --- |
| `// @time` | Elapsed time |
| `// @mouse` | Pointer position |
| `// @resolution` | Canvas size |
| `// @mic.volume`, `// @mic.bands` | Microphone audio |
| `// @tab.volume`, `// @tab.bands` | Audio of a shared tab |
| `// @tap.bpm` | Tempo tapped with `Esc` or the status bar button |
| `// @cam.frame` | Camera texture |
| `// @tab.frame` | Shared tab texture |
| `// @sampler` | Texture sampler |

## Shortcuts

| Keys | Action |
| --- | --- |
| `⌘↵` | Render the shader |
| `⌥↵` | Ask OpenAI to do what the comment under the caret says, or cancel it |
| `⇥` / `⇧⇥` | Indent or outdent the selected lines |
| `⌘/` | Comment or uncomment the selected lines |
| `⌘D` | Select the word under the caret, then its next occurrence |
| `⌘E` | Hide or show the editor |
| `⌥R` | Go back to the last rendered code |
| `⌥⇧R` | Reset the editor to the demo code |
| `⌥C` / `⌥M` | Switch to the next camera or microphone |
| `⌥T` | Share a tab, or stop sharing it |
| `Esc` | Tap the beat to set `// @tap.bpm` |
| `Esc` + `↑` / `↓` | Step the tapped tempo by 1 BPM |
| `⌘K` | Show the keyboard shortcuts |

## Development

Elm 0.19.3, Vite, elm-ts-interop, Tailwind v4 and TypeScript, run with [Bun](https://bun.sh).

```sh
bun install
bun run dev      # dev server
bun run test     # elm-test
bun run build    # production build in dist/
```

Signing in to ChatGPT and asking Codex go through a proxy at `/openai/*`: `vite.config.ts` in development, `vercel.json` in production.

## Deployment

Pushes to `main` deploy to Vercel. GitHub Actions runs the tests and the build on every push and pull request.
