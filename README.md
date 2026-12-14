# Modalka

[![License GPL 3](https://img.shields.io/badge/license-GPL_3-green.svg)](https://www.gnu.org/licenses/gpl-3.0.txt)
[![MELPA](https://melpa.org/packages/modalka-badge.svg)](https://melpa.org/#/modalka)
[![MELPA Stable](https://stable.melpa.org/packages/modalka-badge.svg)](https://stable.melpa.org/#/modalka)

* [What is this?](#what-is-this)
  * [What Modalka is not](#what-modalka-is-not)
  * [Why should I use it then?](#why-should-i-use-it-then)
* [Installation](#installation)
* [Example of use](#example-of-use)
* [Usage](#usage)
  * [How to define translations](#how-to-define-translations)
  * [How to activate the minor mode](#how-to-activate-the-minor-mode)
  * [Change the cursor shape for visual feedback](#change-the-cursor-shape-for-visual-feedback)
* [Customization](#customization)
* [Other solutions](#other-solutions)
  * [Evil](#evil)
  * [Meow](#meow)
  * [Control Mode](#control-mode)
  * [God Mode](#god-mode)
  * [Devil](#devil)
  * [RYO Modal](#ryo-modal)
  * [Bray](#bray)
  * [Modaled](#modaled)
  * [Boon](#boon)
  * [Xah Fly Keys](#xah-fly-keys)
  * [Helix and Kakoune emulations](#helix-and-kakoune-emulations)
* [License](#license)

## What is this?

This is a building kit to help switch to modal editing in Emacs.

In this article I use Vi-inspired terms when I refer to the modes of
operation:

* In the *normal mode* you manipulate existing text and keystrokes typically
  result in editing operations instead of insertion of characters.

* In the *insert mode* keystrokes insert the corresponding characters, i.e.
  it's how Emacs works by default.

### What Modalka is not

* Modalka does not introduce a new keyboard layout for the normal mode; you
  set it up yourself.

* Modalka does not provide new commands for editing.

* Modalka does not support several states: there is only the normal mode,
  which is either on or off. This is by design: since the normal mode only
  translates keys, a single state is enough.

### Why should I use it then?

Modal editing is more efficient, but most importantly, it is better for
health. This package allows its users to switch from tiring `Ctrl`-based key
combinations to editing through normal typing. The transition can be gradual
and the user can define their own layout.

Modalka is also minimal and robust. It is about 180 lines of code and
depends on nothing but Emacs itself. A translated key is bound to the very
command that the target key runs in the current buffer, so bindings that
depend on the major mode are picked up automatically, prefix keys such as
`C-x` can be translated, and `describe-key`, `which-key`, and the like
show the real command. Translations take precedence over the key maps of
all minor modes and of the major mode, they work with input methods, and
the package comes with a test suite.

## Installation

The package is available via MELPA, so you can just type `M-x
package-install RET modalka RET`.

If you would like to install the package manually, download or clone it and
put on Emacs' `load-path`. Then you can require it in your init file like
this:

```emacs-lisp
(require 'modalka)
```

## Example of use

Here is a simple collection of translations that an Emacs user could easily
adopt:

```emacs-lisp
(modalka-define-kbd "W" "M-w")
(modalka-define-kbd "Y" "M-y")
(modalka-define-kbd "a" "C-a")
(modalka-define-kbd "b" "C-b")
(modalka-define-kbd "e" "C-e")
(modalka-define-kbd "f" "C-f")
(modalka-define-kbd "g" "C-g")
(modalka-define-kbd "n" "C-n")
(modalka-define-kbd "p" "C-p")
(modalka-define-kbd "w" "C-w")
(modalka-define-kbd "y" "C-y")
(modalka-define-kbd "SPC" "C-SPC")
```

One can type `M-x modalka-mode` to try it. When in the normal mode
(`modalka-mode`) with such a setup, two lines of text can be killed like
this: `SPC n n w`. Note that Modalka can translate sequential key bindings
such as `x ;`, too.

Numeric prefixes can also be added:

```emacs-lisp
(modalka-define-kbd "2" "C-2")
```

Now twenty-two lines can be killed with `SPC 2 2 n w`.

For an example of a complete setup see [this][my-setup].

## Usage

Modalka is implemented as a minor mode called `modalka-mode`. This section
describes how to set up efficient modal editing and provides some tips.

### How to define translations

There is a set of functions to define key translations and to remove them:

* `modalka-define-key`
* `modalka-remove-key`

Here are the versions that wrap their arguments with `kbd`:

* `modalka-define-kbd`
* `modalka-remove-kbd`

Using these functions it's easy to set up a translation map.

A translation is resolved every time the key is pressed, so the actual key
runs whatever the target key is bound to in the current buffer. This works
for prefix keys, too:

```emacs-lisp
(modalka-define-kbd "x" "C-x")
```

With this translation `x C-s` saves the buffer. Since the actual key runs
the target command directly, `this-command`, `describe-key`, `which-key`,
and the like see that command and not a wrapper around it. Translations to
keys that are not bound do nothing. Keys that you have not translated keep
their usual meaning in `modalka-mode`, so letters still insert themselves.

If you want to bind a command in `modalka-mode` without performing a
keybinding translation, remember that `modalka-mode` has an associated key
map called `modalka-map`. So you can do the following:

```emacs-lisp
(define-key modalka-map (kbd "Q") #'my-command)
```

`modalka-map` is registered in `emulation-mode-map-alists`, which means that
its bindings take precedence over the bindings of all other minor modes and
of the major mode. Only `overriding-terminal-local-map`,
`overriding-local-map`, and `keymap` text and overlay properties—the
mechanisms used by things like `isearch` and completion popups—still win
over it.

Before version 0.2.0 the key map was called `modalka-mode-map` and it was an
ordinary minor mode map, so whether it won over another minor mode depended
on the order in which the modes happened to be loaded. The old name is
still available as an obsolete alias.

### How to activate the minor mode

One should bind a key to toggle `modalka-mode`. This should be an easy key—
one keystroke, easy to reach. I would even advise binding `;` or `Enter`:

```emacs-lisp
(global-set-key (kbd "<return>") #'modalka-mode)
```

The next thing to decide is whether `modalka-mode` should be enabled by
default. `modalka-mode` can be enabled everywhere (except for the
minibuffer) by activating `modalka-global-mode`:

```emacs-lisp
(modalka-global-mode 1)
```

It is also possible to give Modalka a list of major modes where it should
not be enabled:

```emacs-lisp
(add-to-list 'modalka-excluded-modes 'magit-status-mode)
```

However, one may choose to enable `modalka-mode` only in conjunction with
certain major modes:

```emacs-lisp
(add-hook 'text-mode-hook #'modalka-mode)
(add-hook 'prog-mode-hook #'modalka-mode)
```

This is a whitelisting approach. `modalka-global-mode` and
`modalka-excluded-modes` implement a blacklisting approach.

### Change the cursor shape for visual feedback

`modalka-mode` comes with a lighter—`↑`. I don't recommend disabling it
because it is nice to have an indication of whether `modalka-mode` is active
or not. Furthermore, one can make the current editing mode even more
conspicuous by changing the cursor shape. I suggest using the vertical bar
cursor in the insert mode and the box cursor in the normal mode. Modalka
uses the cursor specified in the `modalka-cursor-type` variable, so the
whole setup might look like this:

```emacs-lisp
(setq-default cursor-type '(bar . 1))
(setq modalka-cursor-type 'box)
```

## Customization

`modalka-mode` is a normal minor mode. This means that you can use the
`modalka-mode-hook` to define mode-specific hooks. You can use the
customization interface to customize Modalka-related variables like this:
`M-x customize-group modalka RET`.

## Other solutions

In this section I describe other solutions and compare them with this
package. Most of them do more than Modalka: they bring their own layouts,
editing commands, or states. I try to show what that costs and why
Modalka may be worth trying out.

### Evil

Emulation of the Vi-style modal editing for Emacs is provided by several
different packages, including the built-in Viper, but the most advanced is
[Evil][evil]. What's wrong with it? Emacs is very flexible and can be Vi,
with some effort, but Emacs is not Vi. Emacs has different keybindings for
movement, etc. that permeate its whole ecosystem. Once `evil-mode` is used
to edit text, one needs to either accept that text editing is done with a
set of key bindings that differs from everything else, or to try to
convert Emacs further. To convert Emacs further one needs more bridge
packages: `evil-collection`, which alone covers more than 200 modes,
`evil-org`, etc. The sort of conversion can never be fully complete. Evil
by itself is fairly complex and hooks deep into Emacs internals. It can
cause incompatibilities with other packages. It also makes it harder to
hack Emacs.

### Meow

[Meow][meow] is the most popular of the modal editing packages that
appeared after Modalka. Like Modalka, it comes without a default layout,
but that is where the similarity ends. Meow is about 8,000 lines of code,
more than 40 times the size of Modalka. It has five states (normal,
insert, motion, keypad, and beacon), more than a hundred commands built
around Kakoune-style selections, its own system of text objects, numbered
hints for extending selections, a state for batch editing with keyboard
macros, a cheat sheet, a tutorial, and shims for about twenty packages and
Emacs features, from Company and Corfu to Magit and Ediff. Its keypad
re-implements prefix keys so that `SPC x f` runs `C-x C-f`—something that
Modalka gets from a single translation. Some of this is clever, but I doubt
that most users need it, and every extra piece is something to learn and
something that can break when other packages change. The shims show that
Meow is on the same path as Evil: the more it replaces, the more it has to
patch.

Meow can bind a key to another key, e.g. `("n" . "C-n")`, but even this
basic feature is weaker than in Modalka:

* Every such binding runs a generated wrapper command, so `describe-key`
  shows a command like `meow-dispatch_3` instead of `next-line`.

* By default, a key bound to a prefix key such as `C-x` enters Meow's
  keypad instead of acting as a real prefix key.

* In the normal state, letters that you have not bound do nothing. With
  Modalka they keep their usual meaning, which makes a gradual transition
  easier.

Modalka takes the opposite approach: it does one thing, translating keys,
and leaves the rest to Emacs and to you. If you already know the standard
Emacs bindings, you don't need a new editing model on top of them, only
single keys for the commands that you use most.

### Control Mode

[Control Mode][control-mode] generates its key bindings once, when it is
enabled, by turning the `C-` and `M-` bindings that are active at that
moment into bindings without modifiers. The result goes stale as soon as a
minor mode is enabled, a key map changes, or point moves into an overlay
with its own key map. It also replaces bindings that should not be
touched: for example, `C-f` ends up running `forward-sexp`. The package
has not been updated since 2016, and in Emacs 31 it fails to start unless
`kmacro` has already been loaded.

### God Mode

[God Mode][god-mode] can be considered an improvement on `control-mode`:
it looks up the target of a key every time the key is pressed, so it does
not go stale. However, compared to Modalka, God Mode has certain
downsides:

* Design decisions are made for you. You can change something (because it's
  Emacs), but forming the entire key map is not meant to be done by the
  user.

* The implementation is far more involved. God Mode reads key sequences
  itself and every key in its map runs `god-mode-self-insert`, so even
  `describe-key` needs a replacement. What you get in return is access to
  all existing `C-` and `M-` bindings without any configuration.

* Its key map is an ordinary minor mode map, so whether it wins over other
  minor modes depends on the load order. `modalka-map` always takes
  precedence over minor and major mode maps.

* Unlike Modalka, God Mode doesn't work with input methods.

* You don't need to write hooks to change the shape of the cursor according
  to the current mode with Modalka; it handles this for you.

### Devil

[Devil][devil] is not a modal editing package. It turns the comma into a
leader key that translates the keys that follow into `Ctrl` and `Meta`
combinations, e.g. `, x , f` becomes `C-x C-f`. The rules are customizable
string substitutions and the result is looked up as you type, so
mode-specific bindings work. However, every modifier turns into one or two
extra key presses: `, x , f` is four keys for `C-x C-f` and `, m x` is
three keys for `M-x`. With Modalka, frequent commands get single keys
instead.

### RYO Modal

[RYO Modal][ryo-modal] is inspired by Modalka and, like it, comes without
predefined key bindings. On top of that it offers keyword arguments for
chaining commands (`:first`, `:then`), leaving the normal mode after a
command (`:exit`), and binding keys only in certain major modes (`:mode`),
as well as integration with Hydra and `use-package` and a command that
repeats the last command run through its key map. If you want these
features out of the box, RYO Modal may suit you better. However, compared
to Modalka, it has certain downsides:

* When the target of a binding is a key, RYO Modal looks up its command
  once, at definition time. Later changes to the target binding are not
  picked up, keys that are bound only by a major mode, such as `C-c C-c`,
  cannot be translated, and translating a prefix key such as `C-x` signals
  an error. Modalka resolves translations on every key press in the current
  buffer.

* Bindings that use keyword arguments run a generated wrapper command, so
  `this-command` and the tools that rely on it see the wrapper rather than
  the actual command.

* Whether its bindings win over those of other minor modes depends on the
  load order and on whether `:mode` bindings apply in the buffer.
  `modalka-map` always takes precedence over minor and major mode maps.

* It doesn't work with input methods.

### Bray

[Bray][bray] is the package closest to Modalka in spirit: a blank slate
without a layout or editing commands, which also puts its key maps in
`emulation-mode-map-alists`. Instead of one normal mode, it lets you
define any number of states, each with its own key maps, cursor, and
hooks, and it turns the input method off in states that are not meant for
typing. It is about four times the size of Modalka and requires Emacs 29.1
or later. More importantly, Bray doesn't translate keys: you bind commands
directly. Every command has to be bound by hand, a key like `C-c C-c`
whose meaning depends on the major mode needs a separate binding in every
mode, and a prefix key such as `C-c` can only be bound to a fixed key map,
which misses what the current major mode puts under it. [Meep][meep], by
the same author, is a large collection of editing commands with an
example layout meant to be used with Bray.

### Modaled

[Modaled][modaled] is inspired by Modalka, Evil, and Meow. It also comes
without key bindings and lets you define several states, each one a minor
mode with its own key map and cursor. Like Bray, it binds commands. Its
`:inherit` option copies the binding of a key from another key map, but
only once, when you define it, so later changes and bindings that depend
on the buffer are not picked up. Modaled doesn't handle input methods.

### Boon

[Boon][boon] is a complete modal editing system with emphasis on
ergonomics. It borrows Vi's grammar of operators and text objects, but not
its keys: movement is on the right hand, editing is on the left, and there
are versions of the layout for Qwerty, Qwertz, Colemak, Dvorak, and
Workman. Boon respects Emacs conventions where it can, e.g. `x` acts as
`C-x`, but it decides the layout for you, brings its own commands, and
depends on several third-party packages. It may take some time to learn it
and I'm not entirely sure it will make much difference. Modal editing is
easier, but ergonomic layout in the normal mode is somewhat optional for
most people.

[Fingers][fingers] was a similar package tuned for the *Workman* layout.
It has not been updated since 2016 and does not load in Emacs 31 without
the obsolete `cl` library.

### Xah Fly Keys

[Xah Fly Keys][xah-fly-keys] is a package for ergonomic modal editing with
a predefined layout based on how often commands are used. The layout was
originally designed for *Dvorak*, but the package now translates it to
about 25 keyboard layouts and uses QWERTY by default. It is distributed via
NonGNU ELPA, not MELPA. If you look at source code you'll see that it has
a peculiar collection of editing primitives. For example one can
capitalize text, skipping words like “and”, “to”, “or”, etc.—functionality
that is rarely found in this sort of a package. A good dose of Unicode
support is guaranteed, too.

### Helix and Kakoune emulations

Selection-first editing in the style of Kakoune and Helix is available in
[helix-mode][helix-mode], [Hel][hel], and the older [kakoune.el][kakoune],
which is built on RYO Modal and has not been updated since 2023. These
packages give you a ready-made layout and their own commands. Hel goes as
far as implementing its own multiple cursors, and its author says that it
can be used without knowing Emacs key bindings at all. What I said about
Boon applies here as well, with the extra caveat that you adopt the key
bindings of another editor.

Finally, some tools are often mentioned next to modal editing packages,
but they solve a different problem. `repeat-mode`, which is built into
Emacs, lets you repeat a command with the last key of its binding, e.g.
`C-x o o o`, until you press any other key. [Hydra][hydra] and Transient,
which is also built in, give you menus of related commands. They
complement modal editing rather than replace it.

## License

Copyright © 2015–present Mark Karpov

Distributed under GNU GPL, version 3.

[my-setup]: https://github.com/mrkkrp/nixos-config/blob/1125b8f3bd0858c5674bec00576fc3ce7067edc2/pkgs/emacs/mk-packages.el#L656-L779
[evil]: https://github.com/emacs-evil/evil
[meow]: https://github.com/meow-edit/meow
[control-mode]: https://github.com/stephendavidmarsh/control-mode
[god-mode]: https://github.com/emacsorphanage/god-mode
[devil]: https://github.com/susam/devil
[ryo-modal]: https://github.com/Kungsgeten/ryo-modal
[bray]: https://codeberg.org/ideasman42/emacs-bray
[meep]: https://codeberg.org/ideasman42/emacs-meep
[modaled]: https://github.com/DCsunset/modaled
[boon]: https://github.com/jyp/boon
[fingers]: https://github.com/fgeller/fingers.el
[xah-fly-keys]: https://github.com/xahlee/xah-fly-keys
[helix-mode]: https://github.com/mgmarlow/helix-mode
[hel]: https://github.com/helheim-emacs/hel
[kakoune]: https://github.com/jmorag/kakoune.el
[hydra]: https://github.com/abo-abo/hydra
