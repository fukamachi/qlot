# Qlot

[![Build Status](https://github.com/fukamachi/qlot/workflows/CI/badge.svg)](https://github.com/fukamachi/qlot/actions)
[![](https://api.quickdocs.org/badge/qlot.svg)](https://quickdocs.org/qlot)

**Qlot** (pronounced `kyü-'lät`, like culotte) is a project-local library installer using Quicklisp facility. This aims to be like [Bundler](http://bundler.io) of Ruby or [Carton](http://search.cpan.org/~miyagawa/Carton/lib/Carton.pm) of Perl.

## Trying Qlot 2.0

This is the `next` branch, where Qlot 2.0 is developed. You can try it beside a released Qlot: it lives in its own directory and is run as `qlot2`, beside the released `qlot` command. Both use the same project-local `.qlot/` and shared cache (normally `$HOME/.cache/qlot/`). Qlot 2 can change the dependencies installed in a project and migrate its qlfile.
The released `qlot` cannot read a `qlfile` written by `qlot2 init` or `qlot2 migrate`.

On Linux and macOS:

```shell
$ git clone --branch next https://github.com/fukamachi/qlot ~/.local/share/qlot-next
$ ~/.local/share/qlot-next/scripts/setup.sh
$ mkdir -p ~/.local/bin
$ ln -s "$HOME/.local/share/qlot-next/bin/qlot2" "$HOME/.local/bin/qlot2"
$ qlot2 --version
Qlot 2.0.0 (in development)
```

`$HOME/.local/bin` needs to be in your `PATH`. Windows can use the Roswell script below.

To update it, run `git -C ~/.local/share/qlot-next pull` and then `scripts/setup.sh` there again.

If you already installed the development version as `qlot-next`, update the checkout as above. Replace its old symbolic link, which now points to a missing file:

```shell
$ unlink "$HOME/.local/bin/qlot-next"
$ ln -s "$HOME/.local/share/qlot-next/bin/qlot2" "$HOME/.local/bin/qlot2"
```

Both versions use the ASDF system and Lisp package `qlot`, so a Lisp image or Roswell installation holds one version at a time.
`qlot2 exec` gives the Qlot 2 source tree precedence in ASDF's source registry. To run the released command inside it, remove that setting and the project-local Quicklisp setting from the command's environment:

```shell
$ qlot2 exec env -u CL_SOURCE_REGISTRY -u QUICKLISP_HOME qlot --version
```

Use the released command on projects with a Qlot 1 `qlfile`.

## Table of Contents

* [Usage](#usage)
* [What Qlot is trying to solve](#what-qlot-is-trying-to-solve)
* [Requirements](#requirements)
* [Installation](#installation)
  * [Automatic installer](#automatic-installer-qlot-2)
  * [via Roswell](#via-roswell)
  * [via Quicklisp](#via-quicklisp)
  * [Manual installation](#manual-installation)
  * [Install from source](#install-from-source)
  * [via Docker](#via-docker)
* [Optional settings](#optional-settings)
  * [ASDF configuration to prevent from loading by mistake](#asdf-configuration-to-prevent-from-loading-by-mistake)
  * [HTTP proxy](#http-proxy)
* [Tutorial](#tutorial)
* [Shared Dependency Cache](#shared-dependency-cache)
* [qlfile syntax](#qlfile-syntax)
  * [Migrating an old qlfile](#migrating-an-old-qlfile)
* [Priorities of distributions](#priorities-of-distributions)
* [Working with SLIME](#working-with-slime)
  * [Lem](#lem)
  * [Emacs](#emacs)
  * [Vim/Neovim](#vimneovim)
* [Working with local git repositories](#working-with-local-git-repositories)
* [Examples](#examples)
  * [Building a Docker image](#building-a-docker-image)

## Usage

### Shell

```
$ cd /path/to/myapp

# Initialize the project to start using Qlot.
$ qlot2 init

# Install libraries project-locally.
$ qlot2 install

# Add the upstream version of a library
$ qlot2 add mito --upstream

# Add a library from GitHub
$ qlot2 add fukamachi/anypool

# Update specific libraries
$ qlot2 update mito

# Run a REPL with a project-local Quicklisp
$ qlot2 exec sbcl
```

### REPL (experimental)

```common-lisp
;; Move to the project root
;; (not necessary if the REPL is invoked by 'qlot2 exec')
(setf qlot:*project-root* #P"/path/to/project/")

;; Initialize the project to start using Qlot.
(qlot:init #P"/path/to/project/")

;; Install libraries project-locally.
(qlot:install)

;; Add the upstream version of a library
(qlot:add :mito :upstream t)

;; Add a library from GitHub
(qlot:add "fukamachi/anypool")

;; Update specific libraries
(qlot:update :mito)
```

## What Qlot is trying to solve

We have Quicklisp, the central library registry. It made installation of libraries damn easy.

However, what only you can specify is the month of distribution. Which means you have to use all libraries of the same moment and you cannot use a newer/older version of a library for your project.

"local-projects/" or ASDF configurations may be a solution to this problem, but there are a couple of problems.

1) *They are not project-local.* If you have multiple projects that use different versions of the same library, it would be a problem.

2) *They are difficult to fix the version or to update them.* If your project needs to work on other than your machine, for instance on other people's machines or on servers, the version of depending libraries should be the same.

This is what Qlot is trying to solve.

## Requirements

* [Roswell](https://github.com/roswell/roswell/) or [SBCL](https://www.sbcl.org/)
* OpenSSL (Unix only)
  * **[Ubuntu/Debian]** `sudo apt install libssl-dev`
  * **[macOS]** `brew install openssl`
* git (for installation from git repositories)

## Installation

### Automatic installer (Qlot 2)

```shell
$ curl -L https://raw.githubusercontent.com/fukamachi/qlot/next/scripts/qlot-installer.sh | sh
```

It also requires `curl` (or `wget`) and `tar`. Add the bin directory printed by the installer to your PATH.
The default installation directory is `$HOME/.qlot2/qlot2` (or `$XDG_DATA_HOME/qlot2/qlot2` when set).
For root it is `/usr/local/lib/qlot2`.

To uninstall Qlot 2 with the default user installation path:

```
$ "$HOME/.qlot2/qlot2/scripts/qlot-uninstaller.sh"
```

If you set `XDG_DATA_HOME`, run `"$XDG_DATA_HOME/qlot2/qlot2/scripts/qlot-uninstaller.sh"`.
For a root installation, run `sudo /usr/local/lib/qlot2/scripts/qlot-uninstaller.sh`.
If you set custom installation paths with `QLOT2_HOME`, `QLOT2_BIN_DIR`, or `QLOT2_SOURCE_DIR`, use those settings again when uninstalling.

### via Roswell

If you're already using Roswell, Qlot can be installed by `ros install`.

```shell
# Install from the Quicklisp dist
$ ros install qlot
# Or, install the latest version from the git repository
$ ros install fukamachi/qlot

# For older Roswell (Not required since v23.10.14.114 or above)
$ ros -e '(ql:quickload :qlot/distify)'
```

Roswell adds an executable script under `$HOME/.roswell/bin`. Make sure the directory exists in `$PATH`.

```shell
$ which qlot
/Users/fukamachi/.roswell/bin/qlot
```

Run `ros update qlot` to update Qlot.

To try Qlot 2 with Roswell, clone the next branch and install its scripts from the checkout.

```shell
$ git clone --branch next https://github.com/fukamachi/qlot
$ cd qlot
$ ros -S "$PWD" install qlot
```

This installs the `qlot2` script into `$HOME/.roswell/bin`, and running `git pull` and `ros -S "$PWD" install qlot` updates it.
Both versions share the ASDF system `qlot`, so a Roswell installation holds only one version at a time.

### via Quicklisp

If [Quicklisp](https://www.quicklisp.org/) is set up on your home directory, Qlot can be installed by `ql:quickload`.

```common-lisp
(ql:quickload :qlot)
```

Use functions exported by `qlot` package for using Qlot.

To update Qlot, run `(ql:update-all-dists)` in the REPL.

### Manual installation

If you don't use both Roswell and Quicklisp for some reason, Qlot also can be installed manually.

The advantage of this method is no dependencies are required other than `sbcl` and `OpenSSL`.

```shell
# Getting the latest version
$ curl -sL https://api.github.com/repos/fukamachi/qlot/releases/latest | jq -rM '.name'
1.3.5
```

```shell
$ curl -L https://github.com/fukamachi/qlot/releases/download/1.3.5/qlot-1.3.5.tar.gz -o qlot.tar.gz
$ tar xfz qlot.tar.gz
$ cd qlot
$ scripts/setup.sh
$ sudo scripts/install.sh
```

### Install from source

These steps install the `qlot2` command.

```shell
$ git clone --branch next https://github.com/fukamachi/qlot
$ cd qlot
$ scripts/setup.sh
$ sudo scripts/install.sh
```

To update Qlot, run `git pull && scripts/setup.sh`.

**WARNING**: Don't add the Qlot source directory to any ASDF loadable directories, such as `~/common-lisp` or `~/quicklisp/local-projects`. ASDF accidentally loads dependencies of Qlot in a REPL even in case you don't need it. (See also [ASDF configuration](#asdf-configuration-to-prevent-from-loading-by-mistake) section)

### via Docker

[![Docker Pulls](https://img.shields.io/docker/pulls/fukamachi/qlot.svg)](https://hub.docker.com/r/fukamachi/qlot/)

```shell
$ docker run --rm -it fukamachi/qlot:next
```

You can build it by yourself with `docker build`:

```shell
$ git clone --branch next https://github.com/fukamachi/qlot
$ cd qlot
$ docker build -t qlot .
```

## Optional settings

### ASDF configuration to prevent from loading by mistake

ASDF loads any ASD files under a directory `~/common-lisp` including its subdirectories. It is easily understandable and convenient. However, it will lead to a problematic situation which ASDF accidentally loads libraries under ".qlot/" even in case you don't need it.

To avoid the situation, we recommend not to use `~/common-lisp` directory, or add the following lines to your Lisp's init file such as `~/.sbclrc` for SBCL.

```
;; .sbclrc
(require 'asdf)
(push ".qlot" asdf::*default-source-registry-exclusions*)
(asdf:initialize-source-registry)
```

Roswell doesn't require this setting since it ignores directories starting with a dot.

### HTTP proxy

Qlot sends requests through the proxy in `http_proxy` (or `HTTP_PROXY`). For HTTPS URLs, `https_proxy` (or `HTTPS_PROXY`) takes precedence. Hosts listed in `no_proxy` (or `NO_PROXY`), a comma-separated list of domains or `*`, are reached directly, along with their subdomains.

## Tutorial

### Start using Qlot

```
$ qlot2 init
```

It creates "qlfile" at the root of your project directory, and adds "/.qlot/" to ".gitignore" if the directory is a Git repository. Then run `qlot2 install`, which creates "qlfile.lock" and a directory ".qlot/".

`qlfile` is a file clarifying the project dependencies. See [qlfile syntax](#qlfile-syntax) for the details.

`qlfile.lock` is similar to `qlfile` except the library versions are clarified. This will ensure that other developers or your deployment environment use exactly the same versions of libraries you just installed.

Make sure you add `qlfile` and `qlfile.lock` to your version-controlled repository.

```
$ git add qlfile qlfile.lock
$ git commit -m 'Start using Qlot.'
```

### Adding a new dependency

To use a library from Quicklisp, add it to `:depends-on` in your `.asd` file and run `qlot2 install`. It needs no entry in `qlfile`. Use `qlot2 add` for a library from another source, or to choose its version:

```
$ qlot2 add <library name>              # Add an entry for a Quicklisp library to qlfile
$ qlot2 add <library name> --upstream   # Add an upstream version of a Quicklisp library
$ qlot2 add <username/repository>       # Add a new library from a GitHub repository
```

You can also edit a `qlfile` file directly. See [qlfile syntax](#qlfile-syntax) section to know how to write it. Be sure to run `qlot2 install` to install new dependencies.

### Updating the project-local Quicklisp

You can update the version of dependencies via:

```
$ qlot2 update

# Update a specific project
$ qlot2 update mito
$ qlot2 update mito sxql
```

It will also overwrite `qlfile.lock`.

## Commands

### install

`qlot2 install` will install Quicklisp and libraries that are declared in `qlfile` project-locally. `qlfile.lock` will be used with precedence if it exists.

```
$ qlot2 install
$ qlot2 install --no-cache   # Disable shared cache for this invocation
```

### update

`qlot2 update` will update the project-local `.qlot/` directory using `qlfile`.

```
$ qlot2 update
$ qlot2 update --no-cache    # Disable shared cache for this invocation

# Update a specific project
$ qlot2 update mito
$ qlot2 update mito sxql
```

### add

`qlot2 add` will add an entry to `qlfile` and invoke `qlot2 install` internally. It replaces an existing entry if a library with the same name already exists. A missing or empty `qlfile` is created.

It takes a source, a name and the arguments of the source, as in `qlot2 add git datafly https://github.com/fukamachi/datafly.git`. The source can be left out for Quicklisp and GitHub. With `--dev`, the library goes into `:dev-dependencies`.

```
$ qlot2 add mito                                # ("mito")
$ qlot2 add mito --upstream                     # ("mito" :ql :upstream)
$ qlot2 add fukamachi/datafly                   # ("datafly" :github "fukamachi/datafly")
$ qlot2 add fukamachi/datafly --branch stable   # ("datafly" :github "fukamachi/datafly" :branch "stable")
$ qlot2 add ultralisp egao1980-cl-idna          # ("egao1980-cl-idna" :ultralisp :latest)
$ qlot2 add --dev fukamachi/rove                # into :dev-dependencies
```

### remove

`qlot2 remove` will remove libraries from `qlfile` and invoke `qlot2 install` internally.

```
$ qlot2 remove mito
$ qlot2 remove mito datafly   # can specify multiple names
```

### migrate

`qlot2 migrate` rewrites a `qlfile` of the old form into sections. See [Migrating an old qlfile](#migrating-an-old-qlfile).

### exec

`qlot2 exec` does following:

* configures ASDF's source registries;
* executes given command with arguments.

Here are few useful commands:

* `qlot2 exec ros emacs` - starts Emacs for development. Inferior lisp will use only
  systems, installed by `qlot2 install`. If you want to use systems from directories other than
  current and `./.qlot/`, then set `CL_SOURCE_REGISTRY` variable before starting `qlot2`.
  This can be useful in case, if you have development versions of some systems, for example,
  in `~/common-lisp/` directory and want to use them during project development:

  ```
  CL_SOURCE_REGISTRY="$HOME/common-lisp//" qlot2 exec ros emacs
  ```

  Read more about `CL_SOURCE_REGISTRY` in
  [asdf's documentation](https://common-lisp.net/project/asdf/asdf/Shell_002dfriendly-syntax-for-configuration.html).
* `qlot2 exec ros build some-app.ros` - another command, useful, to build a binary
  from systems, fixed in `qlfile` and `qlfile.lock`. This way you can be sure that your builds are stable.

### bundle

`qlot2 bundle` collects and copies all dependencies into a dedicated directory, making your application runnable without requiring Qlot or Quicklisp at runtime.

```
$ qlot2 bundle                           # Install into '.bundle-libs'
$ qlot2 bundle --exclude myapp-test      # Install dependencies except for myapp-test
$ qlot2 bundle --output vendor           # Install into 'vendor'
```

To load the bundled libraries, simply load `.bundle-libs/setup.lisp`.

`qlot2 bundle` is ideal for creating self-contained Common Lisp projects, enabling reliable and portable deployment.

## Shared Dependency Cache

Qlot includes a shared dependency cache that reduces disk space and speeds up installations across multiple projects. Dependencies are cached globally in `~/.cache/qlot/` and shared via symbolic links.

When you run `qlot2 install`, Qlot checks if each dependency already exists in the cache. If cached, it creates a symbolic link. Otherwise, it downloads the dependency and saves it to the cache. This means multiple projects using the same version of a library share a single copy on disk.

### Disabling the Cache

To disable caching for a specific invocation, use `--no-cache`:

```shell
qlot2 install --no-cache
qlot2 update --no-cache
```

### Clearing the Cache

To clear the cache, simply delete the cache directory:

```shell
rm -rf ~/.cache/qlot/
```

After clearing the cache, run `qlot2 install` in your projects to reinstall dependencies.

If you use `--cache` or `QLOT_CACHE_DIRECTORY`, delete that directory instead.

Qlot stops with an error when the MD5 of a downloaded archive is not the one listed in its dist, and removes the archive. Earlier versions of Qlot compared only the size, and what they installed or cached is not checked again. To clear it, remove both the cache directory and the `.qlot/` directory of your project, then run `qlot2 install`.

## `qlfile` syntax

"qlfile" starts with the version of its format, followed by sections:

```common-lisp
(:qlot "2.0") ; this file needs Qlot 2.0 or newer
(:overrides
  ("mito" :ql :upstream)
  ("dexador" :github "fukamachi/dexador" :tag "v0.9.0"))
(:dev-dependencies
  ("rove"))
(:dists
  (:quicklisp :latest)
  (:dist "ultralisp" "https://dist.ultralisp.org/"))
```

* `:overrides` lists the libraries whose source or version you choose.
* `:dev-dependencies` lists the libraries used while developing. They are written the same way as overrides and installed by default. A name can't be in both sections.
* `:dists` lists the distributions, and the version of ASDF.

Every section is optional. Comments start with `;`. `qlot2 init` creates a `qlfile` with `(:quicklisp :latest)` in `:dists`.

### Libraries

Use `qlot2 install --no-dev` to omit development entries that none of the project's `.asd` files (including test systems), overrides, or other needed libraries require. A needed development library is installed at its declared source and version, even when the dependency names a different system it provides. `--no-dev` reads the `.asd` files even with `--no-deps` and fails if a required file cannot be read. It may fetch archives to determine which systems they provide.

After a full install, `--no-dev` removes omitted dists, `:path` registry entries and their scripts from `.qlot`. Previously fetched Quicklisp dependencies stay on disk, and local source directories are untouched. The lock file keeps all entries, and `.qlot/no-dev.sexp` records the omitted names. Run `qlot2 install` without the option to restore the tools. `qlot2 bundle` follows the project's systems and skips omitted `:path` entries. The Lisp API accepts `(qlot:install :no-dev t)`.

After `qlot2 install --no-dev`, run `qlot2 check --no-dev` to read the project's `.asd` files again and check the needed libraries. Plain `qlot2 check` reports the omitted entries as missing. `qlot2 exec` uses the recorded omissions without reading the `.asd` files again, so run `check --no-dev` to detect new dependencies on omitted tools. While the omission record exists, the repair hint for a version difference is `qlot2 install --no-dev`. `qlot2 outdated` skips omitted entries. If a system disappears from a local path, the locked dist can supply it when its release is installed. Run `qlot2 install --no-dev` to install a missing release. The Lisp API accepts `(qlot:check :no-dev t)`.

An entry of `:overrides` or `:dev-dependencies` is the project name followed by where it comes from.

#### Quicklisp

```common-lisp
("clack")                      ; from the latest Quicklisp dist, the same as the third line
("clack" :ql "2014-01-13")     ; from the Quicklisp dist of that day
("clack" :ql :latest)          ; from the latest Quicklisp dist
("clack" :ql :upstream)        ; the latest code of the upstream git repository
```

A library you only depend on needs no entry. Write `("name")` when you want the latest Quicklisp release of it in place of what you'd get without an entry: a dist in `:dists` provides it too, or your Quicklisp dist is an older one, chosen in `:dists` or kept in `qlfile.lock`.

#### Ultralisp

```common-lisp
("egao1980-cl-idna" :ultralisp :latest)   ; or a version string
```

#### git

```common-lisp
("clack" :git "https://github.com/fukamachi/clack.git")
("clack" :git "https://github.com/fukamachi/clack.git" :branch "develop")
("datafly" :git "https://github.com/fukamachi/datafly.git" :tag "v0.7.4")
("cl-dbi" :git "https://github.com/fukamachi/cl-dbi.git" :ref "54928984e5756e92ba298aae51de8b95a6b0cf4b")
```

Qlot doesn't authenticate itself, but retrieving from private repository can be done via git's SSH key authentication. This means, if the current user can `git clone`, Qlot also would be possible to do it.

```common-lisp
("myapp" :git "git@github.com:somewrite-adtech/myapp")
```

#### GitHub

```common-lisp
("datafly" :github "fukamachi/datafly")
("datafly" :github "fukamachi/datafly" :branch "develop")
```

`:github` also takes `:tag` and `:ref`. It is similar to `:git`, but it uses GitHub API and tarballs GitHub serves, so it doesn't require "git" command.

GitHub API may return 403 Forbidden when exceeding the rate limit ([API docs](https://docs.github.com/en/rest/using-the-rest-api/rate-limits-for-the-rest-api?apiVersion=2022-11-28)). It happens often because unauthenticated users can only make 60 requests per hour.

Setting an environment variable `GITHUB_TOKEN` to use a custom token raises it to 5,000 requests per hour.

#### http

```common-lisp
("yason" :http "http://netzhansa.com/yason.tar.gz")   ; :md5 "..." checks the file
```

#### Local directory

```common-lisp
("rove" :path "~/Programs/lib/rove")
```

Add a directory to the ASDF's source registry.

#### A library of another dist

```common-lisp
("clack" :ql-dist "quicklisp")   ; :version "..." chooses the version
```

`:ql-dist` takes a specific library from a dist. The name must be `"quicklisp"` or the one in the distinfo of a dist in `:dists`.

### Dists

```common-lisp
(:dists
  (:quicklisp "2014-01-13")                        ; or (:quicklisp :latest)
  (:dist "ultralisp" "https://dist.ultralisp.org/")  ; a version string can follow
  (:asdf "3.3.7.1"))                               ; a newer version of ASDF (Experimental)
```

### Migrating an old qlfile

Before Qlot 2.0, a `qlfile` was written in lines, like `git clack https://github.com/fukamachi/clack.git`. To rewrite it into sections:

```
$ qlot2 migrate
```

It keeps the comments and doesn't change `qlfile.lock`.

Until then, `install`, `exec`, `bundle`, `check` and `outdated` work with the old file, while `add`, `remove`, `update` and `init --dist` stop without changing anything. A file holding only comments is refused by all of them. `qlot2 migrate` rewrites it too.

## Priorities of distributions

When several distributions in `:dists` provide the same library, the one listed lowest is used. Quicklisp is the exception: it has the lowest priority wherever it is listed, so any other dist that provides the library wins over it. An entry of `:overrides` or `:dev-dependencies` wins over every dist in `:dists`.

## Working with SLIME

[SLIME](https://github.com/slime/slime) is the most popular development environment in Common Lisp. However, its REPL always loads the global Quicklisp, not the project-local one.

Here's quick steps to start project-local REPL with SLIME for each text editor:

### Lem

From the project directory, install the project's dependencies with `qlot2 install`.

1. Add [lem-project/micros](https://github.com/lem-project/micros) to `.qlot/local-projects`.

```shell
$ git clone https://github.com/lem-project/micros .qlot/local-projects/micros
```

2. Add the following function to `~/.lem/init.lisp`.

```common-lisp
(define-command slime-qlot-exec (directory)
    ((prompt-for-directory "Project directory: "))
  (lem-lisp-mode:run-slime "qlot2 exec sbcl --load .qlot/setup.lisp"
                         :directory directory))
```

3. Relaunch the Lem, or reload the init file with `M-x lisp-load-file RET ~/.lem/init.lisp`.

4. Invoke `M-x slime-qlot-exec RET /path/to/project/`.

### Emacs

1. Add one of the following functions to `init.el`.

#### a) SLIME

```emacs-lisp
(setq slime-lisp-implementations
      '((sbcl ("sbcl") :coding-system utf-8-unix)
        (qlot ("qlot2" "exec" "sbcl") :coding-system utf-8-unix)))
```

See the [SLIME manual](https://slime.common-lisp.dev/doc/html/Multiple-Lisps.html#Multiple-Lisps) to set up multiple Lisps.

#### b) Sly

```emacs-lisp
(setq sly-lisp-implementations
      '((sbcl ("sbcl") :coding-system utf-8-unix)
        (qlot ("qlot2" "exec" "sbcl") :coding-system utf-8-unix)))
```

See the [Sly manual](https://joaotavora.github.io/sly/#Multiple-Lisps) to set up multiple Lisps.

2. Relaunch the Emacs or load the config file.
3. Invoke `M-- M-x slime RET qlot RET`.

### Vim/Neovim

1. Install [vlime/vlime](https://github.com/vlime/vlime)
2. Add the appropriate configuration to your Vim/Neovim `init.vim`:

   #### If you use Roswell:
   ```vim
   let g:vlime_cl_use_terminal = v:true
   let s:vlime_path = '/path/to/vlime'
   function! VlimeBuildServerCommandFor_qlot(vlime_loader, vlime_eval)
       return ["qlot2", "exec", "ros", "run",
                 \ "--load", s:vlime_path . "/lisp/load-vlime.lisp",
                 \ "--eval", a:vlime_eval]
   endfunction
   function! VlimeQlotExec()
       call vlime#server#New(v:true, get(g:, "vlime_cl_use_terminal", v:false), v:null, "qlot")
   endfunction
   ```

   #### If you use plain SBCL:
   ```vim
   let g:vlime_cl_use_terminal = v:true
   let s:vlime_path = '/path/to/vlime'
   function! VlimeBuildServerCommandFor_qlot(vlime_loader, vlime_eval)
       return ["qlot2", "exec", "sbcl",
                 \ "--load", s:vlime_path . "/lisp/load-vlime.lisp",
                 \ "--eval", a:vlime_eval]
   endfunction
   function! VlimeQlotExec()
       call vlime#server#New(v:true, get(g:, "vlime_cl_use_terminal", v:false), v:null, "qlot")
   endfunction
   ```

3. Relaunch Vim/Neovim
4. Navigate to your project directory with `:cd /path/to/project/` and start Vlime with `:call VlimeQlotExec()`

## Working with local git repositories

`PROJECT_ROOT/.qlot/local-projects` can be used for local git repositories. Symbolic links are also accessible in Qlot environment.

## Examples

### Building a Docker image

```dockerfile
FROM fukamachi/qlot:next AS qlot-env

WORKDIR /app
COPY qlfile* myapp.asd .
RUN qlot2 bundle

FROM debian:bookworm-slim AS main

# Copy SBCL binary
COPY --from=fukamachi/sbcl:2.5.3 /root/.roswell/impls/*/linux/sbcl-bin/2.5.3 /usr/local

WORKDIR /app

# Copy .bundle-libs directory
COPY --from=qlot-env /app/.bundle-libs /app/.bundle-libs

# Run whatever you want
COPY . .

RUN set -x; \
  sbcl --dynamic-space-size 4096 --load .bundle-libs/setup.lisp --eval '(asdf:load-system :myapp)'

CMD ["sbcl", "--load", ".bundle-libs/setup.lisp", "--eval", "(asdf:load-system :myapp)", "--eval", "(myapp:main)"]
```

NOTE: `.bundle-libs/bundle.lisp` renamed to `setup.lisp` from v1.7.0. If it doesn't exist, try using `bundle.lisp`.

## Author

* Eitaro Fukamachi (e.arrows@gmail.com)

## License

See [LICENSE.txt](LICENSE.txt).

The license of bundled Quicklisp installer can be found at [quicklisp-client/LICENSE.txt](quicklisp-client/LICENSE.txt).
