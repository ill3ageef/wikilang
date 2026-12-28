# WikiLang for VS Code

Syntax highlighting and `Cmd+/` comment toggling for `.wl` files.

## Install

**From a release:** download `wikilang-*.vsix` from the [GitHub Releases page](https://github.com/ill3ageef/wikilang/releases), then run:

    code --install-extension wikilang-0.0.1.vsix

**From source:** copy (or symlink) this folder into `~/.vscode/extensions/`, then reload VS Code.

## Building the .vsix

    cd vscode-wikilang
    npx @vscode/vsce package
