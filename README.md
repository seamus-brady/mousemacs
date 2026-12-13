# Mousemacs

[![CI](https://github.com/seamus-brady/mousemacs/actions/workflows/ci.yml/badge.svg)](https://github.com/seamus-brady/mousemacs/actions/workflows/ci.yml)

Mousemacs is an Emacs setup for those who want the power of Emacs but also want to use a mouse.

Mousemacs comes with the following:
- Standard keyboard shortcuts for cut/copy/paste.
- Similar keyboard shortcuts to Visual Studio Code or Sublime Text.
- File open in tabs and can be closed with a menu.
- A useful context menu with useful shortcuts.
- A built in file explorer (NeoTree).

Underneath Mousemacs is still Emacs.

Want Claude Code in it too? [Clodhopper](https://github.com/seamus-brady/clodhopper) builds on Mousemacs, with Claude Code and terminals in the dock.

## Install

- Install Emacs.
- Back up your current emacs config.
- Git clone Mousemacs as below:

```git clone https://github.com/seamus-brady/mousemacs.git ~/.emacs.d```

- Restart Emacs and Mousemacs will take a few moments to download and install all packages.


## Windows: the editor and the dock

Every buffer has a home, so nothing pops up in a random window:

- **The editor** (the main windows) holds files, Untitled buffers, folders and help pages, as tabs.
- **The dock**, one window at the bottom, holds terminals and output (warnings, logs, search results), as tabs. It opens when something goes in it and closes when its last tab does.
- **The file explorer** is on the left.

Each area has its own tabs. Drag the dock's edge to resize it; it keeps that size. Right-click a tab to **Move to Dock** or **Move to Editor**, or to **Show/Hide Dock**. The right-click menu's **Window** submenu can put the dock on the right instead (`mousemacs-dock-side`).

## The welcome page

When Emacs starts with no file to open, a **Welcome** tab shows buttons to start (New File, Open File..., Open Folder...), the files you opened recently, and a few tips. **Help > Welcome** shows it again; untick **Show this at start-up** on it to start with an empty Untitled tab instead. A config built on Mousemacs can add its own sections (`mousemacs-welcome-sections`).

## Reopening files

The files open when Emacs closes are opened again at the next start, in the same tab order, with the same one on screen, and each opens where you left off. Files that have gone, remote files and very large files are skipped. **File > Reopen Files at Start-up** turns this off.

## Going to definitions

Right-click a name in code for **Go to Definition**, **Find References** (in a project) and **Go Back**. A language server (eglot) or a mode that knows its language is used when there is one; otherwise [dumb-jump](https://github.com/jacktasia/dumb-jump) searches the project's text, with nothing to set up.

## Spelling

Misspelt words are underlined as you type: in text, and in code's comments and strings. Right-click one and choose **Fix Spelling...** for suggestions, or to add the word to your dictionary. **Edit > Check Spelling** turns it on or off.

It needs a spelling program, which Mousemacs finds on its own: aspell, hunspell or enchant. On a Mac: `brew install aspell`. On Debian or Ubuntu: `sudo apt install aspell aspell-en`.

## Key Bindings

- Standard key bindings for cut/copy/paste work.
- Switch tabs with Ctrl-Tab and Ctrl-Shift-Tab. Drag a tab onto another to reorder them.
- Home/End work as expected.

| Keys   |      Function    |
|----------|:--------------|
| Ctrl-s | Save file buffer |
| Ctrl-a | Select all   |
| Ctrl-n | New empty file buffer |
| Ctrl-o | Open file |
| Ctrl-k | Close file buffer |
| Ctrl-Shift-b | Open file buffer list |
| Ctrl-Shift-r | Open recent file list |
| Ctrl-q | Quit Emacs |
| Ctrl-w | Switch window |
| Ctrl-f | Find in buffer (Swiper) |
| Ctrl-Shift-p or Standard Emacs M-x | Run command |
| Ctrl-r | Goto anything (Emacs command is imenu-anywhere)|
| Ctrl-e or F8 | Toggle file explorer|
| Ctrl-b | Open other file buffer |
| Ctrl-Return (in a completion prompt) | Use exactly what was typed, e.g. to create a new file whose name matches an existing one |


## Using Mousemacs in another config

Mousemacs can also be the base for your own Emacs config. Put the `mousemacs/` directory somewhere (a git submodule works well), then in your `init.el`:

```elisp
(add-to-list 'load-path "/path/to/mousemacs/mousemacs")
;; optional settings - set them before loading Mousemacs
(setq mousemacs-keybindings nil   ; keep the standard Emacs keys
      mousemacs-theme nil)        ; don't load the Mousemacs theme
(require 'mousemacs)
```

Loaded this way, Mousemacs leaves your `custom-file` alone, doesn't start an Emacs server, and only adds package archives you don't already have. The settings are listed in `mousemacs/mousemacs-custom.el`, or run `M-x customize-group RET mousemacs`.

For a full example, see [Clodhopper](https://github.com/seamus-brady/clodhopper), which loads Mousemacs as a git submodule and adds Claude Code on top.

## Development

Run the tests with `make test`. This loads the config in a sandbox (`.test-home/`, ignored by git) so your own Emacs setup is not touched. The first run downloads all packages, so it takes a minute or two. `make clean` removes the sandbox.

Tests run on GitHub Actions for every push and pull request, on Emacs 28 to 31. Pushing a tag such as `v1.0.0` runs the tests and then publishes a GitHub Release with notes generated from the merged pull requests.

## Screenshots

The main interface with file explorer. Note the friendly 'Files' button on the menu to toggle it:

![Screenshot](/images/screenshot.png)

The file tabs:

![Tabs](/images/tabs.png)

The context menu available on the tab bar:

![Tab menu](/images/tab_menu.png)

The context menu which has shortcuts to lots of useful things such as window tools, buffer lists and more:

![Context menu](/images/context_menu.png)
