---
layout: default
title: Installation
rank: 2
---

# Installing HHP and its Emacs front-end

## Installing HHP

```
% cabal update
% cabal install hhp
```

This installs `hhpc` and `hhpi` to `~/.cabal/bin`. The Emacs front-end is installed to:

- `cabal install`: a directory in the store (e.g. `~/.cabal/store/ghc-9.12.5-4f94/hhp-1.1.0-<hash>/share/`)
- `cabal v1-install`: a directory under `~/.cabal/share/` (e.g. `~/.cabal/share/aarch64-osx-ghc-9.12.5/hhp-1.1.0/`)

## Installing Haskell mode

```
% cd SOMEWHERE
% git clone https://github.com/haskell/haskell-mode.git
% cd haskell-mode
% make
```

## Configuring `~/.emacs.el`

Add the directories for the Emacs front-end and haskell-mode to `load-path`.
Then, put the following in your `~/.emacs.el` or `~/.emacs.d/init.el`:

```
(autoload 'hhp-init "hhp" nil t)
(autoload 'hhp-debug "hhp" nil t)
(add-hook 'haskell-mode-hook (lambda () (hhp-init)))
```

IMPORTANT: if your `haskell-mode-hook` includes `(flymake-mode)`, please remove it.

## Testing

Start Emacs and open a Haskell file with `C-xC-f`. Then try to complete any keyword with `M-C-i`.

## Debugging

`hhpc`/`hhpi` must be compiled by the GHC which you are actually using from Emacs. The versions of the Emacs front-end and `hhpc`/`hhpi` must be the same. To confirm this, type `M-x hhp-debug`.

```
Path: check if you are using intended programs.
	  hhp.el path: /Users/kazu/work/hhp/elisp/hhp.el
	    hhpc path: /Users/kazu/.cabal/bin/hhpc
	    hhpi path: /Users/kazu/.cabal/bin/hhpi
	     ghc path: /usr/local/ghc-8.6.3/bin/ghc

Version: all versions must be the same.
	hhp.el version 0.0.0
	  hhpc version 0.0.0 compiled by GHC 8.6.3
	  hhpi version 0.0.0 compiled by GHC 8.6.3
	The Glorious Glasgow Haskell Compilation System, version 8.6.3
```

If you put `(setq hhp-debug t)` in your `~/.emacs`, you can watch the communication between the Emacs front-end and `hhpi` in the `*HHP Debug*` buffer.

## Customizing

If you want to specify GHC options from Emacs, set `hhp-ghc-options`. 
The following is an example of passing `-i` options to GHC.

```
(setq hhp-ghc-options '("-idir1" "-idir2"))
```

An example of specifying HLint options:

```
(setq hhp-hlint-options '("--ignore=Use camelCase"))
```

