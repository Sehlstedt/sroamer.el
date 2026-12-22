# sroamer.el

Browse, search and edit the notes on your [SRoamer](https://github.com/Sehlstedt/SRoamer) server
from Emacs. Needs Emacs 28.1 or newer and `curl`; no other packages.

## Install

Emacs 30 or newer, in your init file:

```elisp
(use-package sroamer
  :vc (:url "https://github.com/Sehlstedt/sroamer.el" :rev :newest)
  :bind (("C-c n n" . sroamer)
         ("C-c n f" . sroamer-find)))
```

Emacs 29: run this once, then use the same block without the `:vc` line.

```elisp
(package-vc-install "https://github.com/Sehlstedt/sroamer.el")
```

Update with `M-x package-vc-upgrade RET sroamer`.

## First time

1. In the SRoamer web app, make a key under **Settings → API keys**. Read-only is enough for
   browsing; editing needs read & write.
2. Run `M-x sroamer` and enter the server's address and the key.

Emacs asks before it saves the key, and in which file. That is the first file in `auth-sources`,
normally the plain-text `~/.authinfo`. To have it encrypted, put this in your init file first:

```elisp
(setq auth-sources '("~/.authinfo.gpg"))
```

`M-x sroamer-connect` changes the server or key.

## Keys

`M-x sroamer` opens the list in a panel at the bottom (`sroamer-list-height`). Just type to search
names, labels and text, or `#tag` for tags. The note you move to shows in the window above.

| List | |
| --- | --- |
| Any text, `DEL`, `M-DEL`, `C-y` | Search, delete a character or word, paste |
| `↑` `↓` (or `C-p` `C-n`) | Move, showing each note above |
| `RET` | Open the note and close the list, or fold the folder |
| `C-g` | Clear the search; again closes the list and puts back what was above |
| `ESC` | Close the list right away (graphical Emacs; `C-c C-q` works everywhere) |
| `TAB` | Fold the folder |
| `C-o` | Show the note above; again scrolls it |
| `C-c C-s` | Newest first / by folder |
| `C-c C-f` | Showing notes as you move, on or off (`sroamer-follow`) |
| `C-c C-e` `C-c C-o` `C-c C-r` | Edit, open in the browser, sync now |

| Note | |
| --- | --- |
| `n` `p` | Next / previous note in the list, or among the search hits |
| `RET` `TAB` | Follow a link or tag, go to the next one |
| `l` | Back |
| `i` | Jump to a heading |
| `e` `f` `/` `q` | Edit, find another note, the list, close |

While editing, `C-x C-s` saves, `C-c C-c` saves and closes, and `C-c C-k` discards. You get Markdown
highlighting if `markdown-mode` is installed.

## How it syncs

- Notes are downloaded to `sroamer-cache.eld` in your Emacs folder (readable only by you, not
  encrypted), so browsing and searching also work offline. After the first time only changed notes are downloaded.
- It syncs when you open the list and every two minutes while a list or note is on screen
  (`sroamer-sync-interval`).
- Saving goes straight to the server. If the note changed somewhere else meanwhile you choose:
  keep mine, use theirs, or save mine as a copy. If the server can't be reached, the text stays
  unsaved in its buffer.
- Creating, renaming and deleting notes, and showing images, is left to the other apps. Images and
  attachments open in the browser.

## In a terminal

Works with `emacs -nw` on Linux and Windows. Headings get their own colour and space around them,
since a terminal has one text size.

Lines, bullets and icons are drawn in ASCII where Emacs knows the terminal can't show them, and
always when Emacs runs directly in the Windows console.

- Lines and bullets show as `?`: `(setq sroamer-ascii t)`.
- Your Windows terminal shows them fine: `(setq sroamer-ascii nil)`.
- Letters like `åäö` are wrong too: Emacs and the terminal disagree about the encoding. Fix this
  before you edit: notes stay intact, but Emacs may take the letters you type for commands. This
  is common over SSH, when the server has no locale set (`echo $LANG` is empty). Put
  `export LANG=C.UTF-8` in the server's `~/.profile` and log in again, or add this to your init file:

```elisp
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
```

## Tests

```bash
emacs -Q --batch -L . -l test/sroamer-test.el -f ert-run-tests-batch-and-exit
```
