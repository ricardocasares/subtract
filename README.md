# subtract

[![Test](https://github.com/ricardocasares/subtract/actions/workflows/test.yml/badge.svg)](https://github.com/ricardocasares/subtract/actions/workflows/test.yml)

A WGSL shader editor that renders the shader behind the code, using WebGPU.

Live at <https://getsubtract.vercel.app/>. It needs a browser with WebGPU.

## Uniforms

Comments in the shader feed its uniforms and textures:

| Comment                           | Source                                                           |
| --------------------------------- | ---------------------------------------------------------------- |
| `// @time`                        | Elapsed time                                                     |
| `// @mouse`                       | Pointer position                                                 |
| `// @resolution`                  | Canvas size                                                      |
| `// @mic.volume`, `// @mic.bands` | Microphone audio                                                 |
| `// @tab.volume`, `// @tab.bands` | Audio of a shared tab                                            |
| `// @bpm`                         | Tempo, 128 until tapped with `⌥T` or the status bar button       |
| `// @beat`                        | Position in the current beat, 0 to 1, starting again on each tap |
| `// @1` to `// @9`                | Switches, 1 when on and 0 when off, flipped with `⌥1` to `⌥9`    |
| `// @cam.frame`                   | Camera texture                                                   |
| `// @tab.frame`                   | Shared tab texture                                               |
| `// @sampler`                     | Texture sampler                                                  |

## Shortcuts

| Keys         | Action                                                                           |
| ------------ | -------------------------------------------------------------------------------- |
| `⌘↵`         | Render the shader                                                                |
| `⌘⇧↵`        | Ask OpenAI to do what the comment under the caret says                           |
| `⇥` / `⇧⇥`   | Indent or outdent the selected lines                                             |
| `⌘/`         | Comment or uncomment the selected lines                                          |
| `⌘D`         | Select the word under the caret, then its next occurrence                        |
| `⌘E`         | Hide or show the editor                                                          |
| `⌘K`         | Show or hide the keyboard shortcuts, which can reset the editor to the demo code |
| `Esc`        | Leave the other cursors, cancel OpenAI, or let `⇥` leave the editor              |
| `⌥C` / `⌥M`  | Switch to the next camera or microphone, with `⇧` the previous                   |
| `⌥S`         | Share a tab, or stop sharing it                                                  |
| `⌥T`         | Tap the beat to set `// @bpm`                                                    |
| `⌥-` / `⌥=`  | Step the tapped tempo by 1 BPM                                                   |
| `⌥R`         | Go back to the last rendered code                                                |
| `⌥1` to `⌥9` | Switch `// @1` to `// @9` on or off                                              |
| `⌥0`         | Invert the nine switches                                                         |

Outside macOS, `⌘` is `Ctrl` and `⌥` is `Alt`.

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
