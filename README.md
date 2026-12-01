# operandi-gui

A chat GUI for the [operandi](https://github.com/modus-lisp/operandi) agent, built as a
[warp](https://github.com/modus-lisp/warp) app. warp renders the *conversation* — a keyed,
delta-updated list, which is what warp is good at — and the browser owns the *keyboard*: text is
composed in a plain `<input>`, since warp's gesture vocabulary is deliberately closed and carries no
free text. So: warp for the transcript, the browser for typing — a hybrid, exactly as intended.

It has two surfaces, from one core:

- **Standalone HTTP page** (`:operandi-gui/serve`) — a browser page at `127.0.0.1:8790` with message
  bubbles, light markdown, and a **cold-start session picker** (resume a saved chat or start a new
  one; conversations persist to `~/.operandi/chat-sessions/` via `operandi.session`). Bookmarkable:
  `?s=<id>` opens a chat, `?new` starts one.
- **In-process on a host** (`:operandi-gui` core) — the model, the warp projection, sessions, and the
  agent worker, with **no transport and no framebuffer** (depends on `:warp` — bordeaux-threads,
  nothing pixel — plus `:operandi`). That's what lets a host that already has a link to a phone load
  it and serve the projection directly. It rides the [glass](https://github.com/modus-lisp/glass)
  WebRTC gateway as a warp-dom app on the same data-channel stream as the device manager, so the
  transcript reaches a phone with the keyboard in the phone's real browser.

On the phone surface it also does voice, both ways, on the from-scratch audio stack:

- **speak** — replies are voiced by [chord](https://github.com/modus-lisp/chord) (markdown stripped
  first, so it reads instead of saying "hash hash hash"), and each sentence lights up as it's read.
- **dictate** — [stave](https://github.com/modus-lisp/stave) transcribes the phone's mic into the
  input box for review before you send.

## Run the standalone

```sh
bin/operandi-gui                 # serves http://127.0.0.1:8790/
bin/operandi-gui --help          # the flags: --host, --port, --model, --ppq, --url, ...
```

`bin/operandi-gui` is a Lisp file that runs on `$LISP` (default `sbcl`); on SBCL it restarts
itself with a heap of `OPERANDI_HEAP_MB` (default 4000).  It finds operandi, warp and the
other sibling repos beside this one.  In a running image, `(operandi-gui::main '("--port"
"8790"))` is the same command without a process.

`OPERANDI_CHAT_PORT` / `OPERANDI_CHAT_MODEL` override the defaults. `OPERANDI_CHAT_URL` talks to a
local OpenAI-compatible server instead of OpenRouter (`http://127.0.0.1:8080/v1/chat/completions`;
with no model named it asks the server what it serves), and `OPERANDI_CHAT_HOST` sets the address
to listen on (default `127.0.0.1`: anyone who can reach the page can drive the agent's tools).

## Tests

```sh
bin/test
# operandi-gui: every test passed
```

`bin/test` runs `(asdf:test-system "operandi-gui")`: the command's arguments, in the image.
The page and the agent need a browser and a model, so they are tried by hand.

## Systems

| system | what | depends on |
| --- | --- | --- |
| `operandi-gui` | model, projection, sessions, agent — no transport | `warp`, `operandi` |
| `operandi-gui/serve` | the standalone HTTP host, and `main` (`bin/operandi-gui`) | `operandi-gui`, `warp-dom/serve` |
| `operandi-gui/gateway` | the core on glass's WebRTC gateway: voice, dictation, the phone panel | `operandi-gui` |
| `operandi-gui/test` | the command's arguments | `operandi-gui/serve` |

## License

MIT; see `LICENSE`.
