# Changelog

## 2.1.0 (2026-11-28)

### Security
- Snippets can no longer run Elisp. Backticks and `$(` are escaped, so they stay literal text like in VS Code. This covers snippets from the snippet repo and from Eglot.

### Added
- New variables: `LINE_COMMENT`, `BLOCK_COMMENT_START`, `BLOCK_COMMENT_END` and `CURRENT_TIMEZONE_OFFSET`.
- Variable defaults (`${VAR:default}`) are used when a variable is empty or unknown.
- Snippets that use transforms (`${1/re/fmt/}`) now expand. The transform itself is skipped.
- Buffers that use the same languages now share one snippet cache.
- `global-snippy-minor-mode` now also turns on in `conf-mode` buffers and in any mode listed in `snippy-emacs-to-vscode-lang-alist`.
- Added `LaTeX-mode` and `plain-TeX-mode` to the language list.

### Changed
- `snippy-fix-lsp-snippet-mode` now changes only Eglot's snippets. Yasnippet's own snippets are left alone.
- `git pull` runs in the background. The caches are cleared when it finishes, and errors are reported.
- `snippy-expand` now shows an error when snippy isn't enabled in the buffer or when no snippet has the prefix.
- Without a file, `TM_FILENAME` gives the buffer name instead of "Untitled". `RELATIVE_FILEPATH` is now relative to the project root.
- `UUID` is now a valid v4 UUID.
- Changes to the language list: `editorconfig-mode` is now `editorconfig-conf-mode`. Removed `cpp-mode`, `git-commit-mode`, `js-json-mode`, `json-ts-mode` and `artbollocks-mode`.

### Fixed
- When several snippets share a prefix, all of them are offered, and the one you pick is the one that expands.
- Choosing a completion now expands even when the prefix is an exact match, for example `for` when `fori` also exists.
- Escapes (`\$`, `\}`, `\\`) are handled like in VS Code. A backslash before `{ ( ) " '` is kept.
- Choices handle escaped commas and special characters, and a choice of only spaces is kept.
- Variable values such as the clipboard are inserted as plain text.
- JSON `null` values and broken snippet files no longer cause errors.
- A snippet file listed under several languages is loaded only once.
- The doc popup works for snippets without a description and when the buffer's major mode fails to start.
- Completion candidates are cleared when the mode is turned off.
- `RANDOM_HEX` now covers its full range.

## 2.0.1 and earlier

See the git history.
