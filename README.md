# agda-mode on VS Code

Write [Agda](https://github.com/agda/agda) in VS Code the way you would in Emacs: leave holes in your program, ask Agda what belongs in them, and fill them in step by step.

![Typing → with \\to, loading the file, splitting a goal into two cases, and filling both](docs/first-proof.gif)

- **Work with goals**: case split, refine, give and auto, with the Emacs key bindings
- **Type Unicode**: `\to` for `→`, `\lambda` for `λ`
- **Keep your theme**: Agda highlights your code, and your color theme picks the colors
- **Write literate Agda**: in Markdown, Typst, LaTeX, reStructuredText, Org and Forester

## Quick start

1. Install [agda-mode](https://marketplace.visualstudio.com/items?itemName=banacorn.agda-mode) from the Marketplace.
2. Open an Agda file.
3. Press <kbd>C-c</kbd> <kbd>C-l</kbd> to load it.

If you already have [Agda](https://agda.readthedocs.io/en/latest/getting-started/installation.html) 2.7.0 or later on your `PATH`, that's all. If it is installed elsewhere, add its path to `agdaMode.connection.paths` in the settings. If you don't have Agda, agda-mode can download the [Agda Language Server](https://github.com/agda/agda-language-server) (ALS) for you. See [Connecting to Agda](#connecting-to-agda) for the details.

> <kbd>C-c</kbd> means "press <kbd>Ctrl</kbd> and <kbd>c</kbd> at the same time", on macOS too. For combos like <kbd>C-c</kbd> <kbd>C-l</kbd>, you can hold <kbd>Ctrl</kbd> while pressing <kbd>c</kbd> and then <kbd>l</kbd>.

## Commands

Load a file before using other commands on it: most of them do nothing until you do. They are also in the *Command Palette*, under "Agda".

Commands marked with 🎚 take a <kbd>C-u</kbd> prefix, described in [Normalisation](#normalisation).

### Load and compile

| Command | Keymap |
| :------ | :----- |
| load | <kbd>C-c</kbd> <kbd>C-l</kbd> |
| compile | <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-c</kbd> |
| abort the running command[^3] | <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-a</kbd> |
| quit | <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-q</kbd> |
| quit and restart | <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-r</kbd> |
| switch to a different installation of Agda or ALS | <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-s</kbd> |

### Find goals

| Command | Keymap |
| :------ | :----- |
| next goal | <kbd>C-c</kbd> <kbd>C-f</kbd> |
| previous goal | <kbd>C-c</kbd> <kbd>C-b</kbd> |
| show all goals 🎚 | <kbd>C-c</kbd> <kbd>C-?</kbd> |
| show constraints 🎚[^1] | <kbd>C-c</kbd> <kbd>C-=</kbd> |

### Fill goals

Place the cursor in a goal first. Auto and solve constraints also work outside a goal, where they run on all of them.

| Command | Keymap |
| :------ | :----- |
| give | <kbd>C-c</kbd> <kbd>C-SPC</kbd> |
| give with force[^2] | <kbd>C-u</kbd> <kbd>C-c</kbd> <kbd>C-SPC</kbd> |
| refine | <kbd>C-c</kbd> <kbd>C-r</kbd> |
| refine with a pattern-matching lambda | <kbd>C-u</kbd> <kbd>C-c</kbd> <kbd>C-r</kbd> |
| case split | <kbd>C-c</kbd> <kbd>C-c</kbd> |
| auto 🎚 | <kbd>C-c</kbd> <kbd>C-a</kbd> |
| solve constraints 🎚 | <kbd>C-c</kbd> <kbd>C-s</kbd> |
| elaborate and give 🎚 | <kbd>C-c</kbd> <kbd>C-m</kbd> |

### Inspect a goal

Place the cursor in a goal first.

| Command | Keymap |
| :------ | :----- |
| goal type 🎚 | <kbd>C-c</kbd> <kbd>C-t</kbd> |
| context 🎚 | <kbd>C-c</kbd> <kbd>C-e</kbd> |
| goal type and context 🎚 | <kbd>C-c</kbd> <kbd>C-,</kbd> |
| goal type, context and inferred type 🎚 | <kbd>C-c</kbd> <kbd>C-.</kbd> |
| goal type, context and checked term 🎚 | <kbd>C-c</kbd> <kbd>C-;</kbd> |
| compute helper function type and copy it 🎚[^4] | <kbd>C-c</kbd> <kbd>C-h</kbd> |

### Ask about an expression

These work both inside and outside a goal.

| Command | Keymap |
| :------ | :----- |
| infer type 🎚 | <kbd>C-c</kbd> <kbd>C-d</kbd> |
| compute normal form 🎚 | <kbd>C-c</kbd> <kbd>C-n</kbd> |
| module contents 🎚 | <kbd>C-c</kbd> <kbd>C-o</kbd> |
| why in scope | <kbd>C-c</kbd> <kbd>C-w</kbd> |
| search definitions in scope 🎚 | <kbd>C-c</kbd> <kbd>C-z</kbd> |

### Show or hide arguments

| Command | Toggle | Show | Hide |
| :------ | :----- | :--- | :--- |
| implicit arguments | <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-h</kbd> | <kbd>C-u</kbd> <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-h</kbd> | <kbd>C-u</kbd> <kbd>0</kbd> <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-h</kbd> |
| irrelevant arguments | <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-i</kbd> | <kbd>C-u</kbd> <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-i</kbd> | <kbd>C-u</kbd> <kbd>0</kbd> <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-i</kbd> |

### Normalisation

As in Emacs, prefix a command marked with 🎚 to choose how far Agda normalises the result:

| Command | No prefix | <kbd>C-u</kbd> | <kbd>C-u</kbd> <kbd>C-u</kbd> | <kbd>C-u</kbd> <kbd>C-u</kbd> <kbd>C-u</kbd> |
| :------ | :-------- | :------------- | :---------------------------- | :------------------------------------------- |
| most commands | simplified | neither normalised nor simplified | normal form | weak-head normal form |
| show all goals, auto, solve constraints, helper function type | as is | simplified | normal form | weak-head normal form |
| compute normal form | normal form | ignoring `abstract` | using the `Show` instance | weak-head normal form |

### Not implemented yet

These Emacs commands are missing: remove goals and highlighting (<kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-d</kbd>), and comment/uncomment the rest of the buffer (<kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>M-;</kbd>).

[^1]: The prefixes only have an effect on this command with Agda 2.9.0 or later.
[^2]: Agda still type-checks the expression, but does not recheck the termination of the surrounding function or double-check the elaborated term. Reload the file to run all checks.
[^3]: Needs Agda itself: the Agda Language Server does not support it.
[^4]: With the Agda Language Server, the type is not copied.

## Unicode input

Type a backslash `\` in an Agda file, and the panel shows the keys you can type next and the symbols they give. Use the arrow keys to choose between symbols.

To find out how to type a symbol, use "Lookup Unicode symbol input sequence" (<kbd>C-u</kbd> <kbd>C-x</kbd> <kbd>C-=</kbd>).

Unicode input also works in the input prompt, though it's a bit less powerful.

To turn it off in the editor, set `agdaMode.inputMethod.enabled` to `false`. It stays on in the input prompt.

## Connecting to Agda

agda-mode works with Agda 2.7.0 or later, or with an ALS built with one of those versions.

### Downloading ALS

If agda-mode finds neither Agda nor ALS, it asks whether to download ALS, and saves your answer in `agdaMode.connection.downloadPolicy`. Set it back to `Undecided` to be asked again. What it downloads first depends on your system:

| Your system | First choice |
| :---------- | :----------- |
| Windows, macOS | native build |
| Ubuntu 24.04 or later, on x86_64 | native build |
| other Linux systems | WASM build |
| VS Code in a browser | WASM build, without asking, as it cannot run Agda from your machine |

If a native build fails to download or start, agda-mode tries the WASM build.

The WASM build runs in the [ALS WASM Loader](https://marketplace.visualstudio.com/items?itemName=qbane.als-wasm-loader) extension, which agda-mode offers to install if you don't have it.

### Using several versions

Add the path of each Agda or ALS to `agdaMode.connection.paths`, then switch between them with <kbd>C-c</kbd> <kbd>C-x</kbd> <kbd>C-s</kbd>. agda-mode starts with the one you switched to last, then tries the other paths from the last to the first.

## Literate Agda

| Format | File extension |
| :----- | :------------- |
| Markdown | `.lagda.md` |
| Typst | `.lagda.typ` |
| LaTeX | `.lagda.tex`, `.lagda` |
| reStructuredText | `.lagda.rst` |
| Org | `.lagda.org` |
| Forester | `.lagda.tree` |

## Settings

| Setting | What it does | Default |
| :------ | :----------- | :------ |
| `agdaMode.connection.paths` | where to look for Agda and ALS | `["agda", "als"]` |
| `agdaMode.connection.commandLineOptions` | options passed to Agda or ALS, such as `--without-K --safe` | none |
| `agdaMode.backend` | what Compile produces: `GHC`, `GHCNoMain`, `LaTeX`, `QuickLaTeX`, `JS`, `HTML` or `Dot` | `GHC` |
| `agdaMode.view.panelMountPosition` | where the panel opens: `bottom` or `right` | `bottom` |
| `agdaMode.buffer.fontSize` | font size of the panel | `14` |
| `agdaMode.inputMethod.enabled` | Unicode input in the editor | `true` |
| `agdaMode.highlighting.enabled` | Agda's highlighting in the editor | `true` |

To change the colors, see [Customizing the highlighting](docs/highlighting.md).

## Troubleshooting

### Agda files won't load, or commands don't work

Another extension may be using the same keys, often the [Vim extension](https://marketplace.visualstudio.com/items?itemName=vscodevim.vim). Search for the keys in "Preferences: Open Keyboard Shortcuts" to find out.

### Give does not work on macOS

By default, macOS uses <kbd>C-SPC</kbd> to switch input sources, so <kbd>C-c</kbd> <kbd>C-SPC</kbd> may never reach VS Code. Change the macOS shortcut in the Keyboard settings, or use refine (<kbd>C-c</kbd> <kbd>C-r</kbd>) instead.

### Backslash does not start Unicode input

Open "Preferences: Open Keyboard Shortcuts" and change the key of "Agda: Activate input method" (`agda-mode.input-symbol[Activate]`). It is bound to the physical `[Backslash]` key, which may be elsewhere on your keyboard layout.

### Seeing what Agda is doing

Run "Agda: Open Debug Buffer" from the *Command Palette* to read Agda's debug messages.

## Contributing

See [CONTRIBUTING.md](CONTRIBUTING.md).
