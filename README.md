# subtract

[![Test](https://github.com/ricardocasares/subtract/actions/workflows/test.yml/badge.svg)](https://github.com/ricardocasares/subtract/actions/workflows/test.yml)

A WGSL shader editor that renders the shader behind the code, using WebGPU.

Live at <https://getsubtract.vercel.app/>. It needs a browser with WebGPU.

## Uniforms

Comments in the shader feed its uniforms and textures:

| Comment                           | Source                                                            |
| --------------------------------- | ----------------------------------------------------------------- |
| `// @time`                        | Elapsed time                                                      |
| `// @mouse`                       | Pointer position                                                  |
| `// @resolution`                  | Canvas size                                                       |
| `// @mic.volume`, `// @mic.bands` | Microphone audio                                                  |
| `// @tab.volume`, `// @tab.bands` | Audio of a shared tab                                             |
| `// @bpm`                         | Tempo, 128 until tapped with `⌥T` or the status bar button        |
| `// @beat`                        | Position in the current beat, 0 to 1, starting again on each tap  |
| `// @toggle.0` to `// @toggle.4`  | Toggles, 1 when on and 0 when off, flipped with `⌥0` to `⌥4`      |
| `// @pad.0`, `// @pad.1`          | First and second finger on the remote's pad, x, y, then 1 if held |
| `// @slider.0` to `// @slider.4`  | Sliders of the remote, 0 to 1                                     |
| `// @cam.frame`                   | Camera texture                                                    |
| `// @tab.frame`                   | Shared tab texture                                                |
| `// @remote.frame`                | Camera texture of the remote, started with its camera button      |
| `// @mic.spectrum`                | Microphone frequencies, a texture one pixel high, low at the left |
| `// @tab.spectrum`                | Frequencies of a shared tab, the same way                         |
| `// @sampler`                     | Texture sampler                                                   |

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
| `⌥0` to `⌥4` | Switch `// @toggle.0` to `// @toggle.4` on or off                                |

Outside macOS, `⌘` is `Ctrl` and `⌥` is `Alt`.

## Remote

A phone on the same network can tap the tempo, flip the toggles and feed `// @pad.0`, `// @pad.1` and `// @slider.0` to `// @slider.4`.

1. Press the phone button in the status bar: it shows a four digit code.
2. Open `/r` on the phone and enter the code.

The camera button on the remote streams the phone's back camera to `// @remote.frame`. The phone only allows it over HTTPS.

The two pair through `/api/signal`, then talk directly over WebRTC. The function keeps the offer and the answer in memory, so a pairing that lands on two instances fails: press the button again.

## Development

Elm 0.19.3, Vite, elm-ts-interop, Tailwind v4 and TypeScript, run with [Bun](https://bun.sh).

```sh
bun install
bun run dev      # dev server
bun run test     # elm-test
bun run build    # production build in dist/
```

To use the remote in development, serve the app to the network with `bun run dev:vite --host`.

Signing in to ChatGPT and asking Codex go through a proxy at `/openai/*`: `vite.config.ts` in development, `vercel.json` in production.

## Deployment

Pushes to `main` deploy to Vercel. GitHub Actions runs the tests and the build on every push and pull request.
