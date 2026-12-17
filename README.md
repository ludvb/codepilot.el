<div align="center">

<img src="./assets/logo.svg" width="15%" alt="" />

<h1>codepilot.el</h1>

_Inline completions and next-edit suggestions for Emacs_

</div>

Codepilot previews insertions, replacements, and deletions as you type.
It works with local models, the OpenAI API, and ChatGPT subscriptions.

Press **`C-<return>`** to accept an edit at the cursor. If the edit is
elsewhere in the buffer, the first press jumps to it and the next accepts it.

<div align="center">

<img src="./assets/demo.gif" width="768" alt="Codepilot previewing inline completions in Emacs" />

</div>

## Install

Codepilot requires Emacs 29.1 or later. To try it from a checkout, run
`emacs -Q -L . -l codepilot` in the repository root. For a persistent install,
add the checkout to `load-path` and use `(require 'codepilot)`, or choose
a package recipe below.

<details>
<summary>straight.el with use-package</summary>

```elisp
(use-package codepilot
  :straight (:host github :repo "ludvb/codepilot.el" :files ("*.el" "scripts"))
  :demand t)
```

</details>

<details>
<summary>Doom Emacs</summary>

```elisp
;; packages.el
(package! codepilot
  :recipe (:host github :repo "ludvb/codepilot.el" :files ("*.el" "scripts")))

;; config.el
(use-package! codepilot :demand t)
```

Run `doom sync` and restart Emacs.

</details>

## Choose a backend

**What gets sent?** By default, requests include surrounding text, file
paths, up to five recent edits, and excerpts from up to three other open
files in the same project. If Emacs can't identify a local project, Codepilot
uses only the current buffer. Set `codepilot-related-max-files` and
`codepilot-history-max-entries` to `0` to omit excerpts and history.

**Local server (default).** Install curl and start an OpenAI-compatible
server with an instruction-following model. Use the base URL without `/v1`
and replace the model name below.

```elisp
(setq codepilot-backend 'openai
      codepilot-edit-address "http://localhost:8080"
      codepilot-model "your-chat-model")
```

<details>
<summary><b>OpenAI API key</b></summary>

This option uses curl and API billing. Choose a model available to your
account through Chat Completions.

```elisp
(setq codepilot-backend 'openai
      codepilot-edit-address "https://api.openai.com"
      codepilot-openai-key-source 'auth-source
      codepilot-model "your-api-model")
```

Add the following entry to `~/.authinfo.gpg` in Emacs and save it encrypted.

```text
machine api.openai.com login codepilot password YOUR_API_KEY
```

Alternatively, set `codepilot-openai-key-source` to `'environment` and supply
`OPENAI_API_KEY` in Emacs's environment. Keyed requests require
`https://api.openai.com`. Set the key source back to `nil` for a local server.

</details>

<details>
<summary><b>ChatGPT subscription</b></summary>

On Linux or macOS with Python 3.10+, install the helper dependencies from
the repository root.

```sh
venv="$HOME/.local/share/codepilot-chatgpt/venv"
python3 -m venv "$venv"
"$venv/bin/python" -m pip install -r scripts/requirements-chatgpt.txt
```

Point Emacs at the interpreter.

```elisp
(setq codepilot-chatgpt-python
      (expand-file-name "~/.local/share/codepilot-chatgpt/venv/bin/python"))
```

Run `M-x codepilot-chatgpt-login` and sign in through your browser. Then run
`M-x codepilot-chatgpt-diagnose` to list available models. The diagnostic
uses a fixed test prompt without buffer contents. Choose a listed model and
a reasoning effort it supports.

```elisp
(setq codepilot-backend 'chatgpt
      codepilot-model "your-chatgpt-model"
      codepilot-chatgpt-reasoning-effort "low")
```

Completions use your ChatGPT plan and never fall back to an API key.
Keep `codepilot-chatgpt-directory` private and out of sync folders.

</details>

## Use Codepilot

Run **`M-x codepilot-mode`** to request suggestions automatically after
edits or cursor movement. With Evil, enter Insert state. To enable Codepilot
in all programming buffers, add this to your init file.

```elisp
(add-hook 'prog-mode-hook #'codepilot-mode)
```

`C-<return>` is the only default binding. Run the other commands with `M-x`
or bind them in `codepilot-mode-map`.

| Command | Action |
| --- | --- |
| `codepilot-advance` (`C-<return>`) | Jump to or accept one edit at a time. |
| `codepilot-accept-char`, `codepilot-accept-word`, `codepilot-accept-line` | Accept part of the suggested text. |
| `codepilot-complete-next` | Show the next alternative or generate another after the last one. |
| `codepilot-complete-previous` | Go back to a saved alternative. |
| `codepilot-complete` | Request a fresh suggestion, even with the mode off. |
| `codepilot-clear` | Cancel generation and dismiss suggestions. |

For a replacement, the first partial acceptance removes the entire struck-out
span. The remaining new text stays in preview. A deletion always applies in full.

## Customization

The default `next-edit` profile can change several places in the current
buffer. For insertion only, use a chat profile like this one.

```elisp
(setq codepilot-profile
      '(:format chat :output insertion
        :instructions "Return only the text to insert at <CURSOR>."
        :prompt-template "%{before}<CURSOR>%{after}"))
```

For fill-in-the-middle models, use a server with `/v1/completions` and
replace the tokens below with the ones your model expects.

```elisp
(setq codepilot-profile
      '(:format prompt :output insertion
        :prompt-template "<fim_prefix>%{before}<fim_suffix>%{after}<fim_middle>"
        :parameters ((max_tokens . 256))))
```

Requests time out after 30 seconds by default. Customize `codepilot-edit-timeout`
for local servers and the OpenAI API, or `codepilot-chatgpt-completion-timeout`
for ChatGPT.

See `C-h v codepilot-profiles` for template fields and [DESIGN.md](./DESIGN.md)
for custom decoders and streaming behavior. Check `*codepilot-log*` for errors.

## Tests

Run the offline tests from the repository root.

```sh
emacs -Q --batch -L . -L test \
  --eval '(dolist (file (directory-files "test" nil "-test[.]el$"))
            (require (intern (file-name-base file))))' \
  -f ert-run-tests-batch-and-exit

uv run --no-project --with-requirements scripts/requirements-chatgpt.txt \
  python -B -m unittest discover -s test -p 'test_*.py'
```

## License

[GNU GPL v3 or later](./LICENSE).
