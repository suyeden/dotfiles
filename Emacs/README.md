# Emacs

## Requirements

- Emacs (31.1+)
- git
- Bun
- Node.js
- gcc
- bash
- diff
- Python
- pip

## Setup (Common)

``` bash
# Python
bun add -g pyright
pip install ruff --break-system-packages

# HTML / CSS / JSON
bun add -g vscode-langservers-extracted

# TypeScript / JavaScript
bun add -g typescript-language-server
# Run this in each project
bun add -d typescript@6 prettier eslint

# SQL
pip install sqlparse --break-system-packages
```

## Setup (Windows)

``` bash
# MSYS2 UCRT64
pacman -Syu
pacman -S --needed base-devel mingw-w64-ucrt-x86_64-toolchain
```

下記へのパスを通す
- gcc (MSYS2 UCRT64, C:\msys64\ucrt64\bin)
- bash (Git Bash, C:\Program Files\Git\bin)
- diff (Git Bash, C:\Program Files\Git\usr\bin)
