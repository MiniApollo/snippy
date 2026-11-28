;;; snippy-tests.el --- Tests for snippy.el  -*- lexical-binding:t -*-

;; Copyright (C) 2026 Mark Surmann

;; Author: Mark Surmann <surmannmark@gmail.com>
;; Assisted-by: Claude:Opus 5.5
;; Created: 28 Jan 2026

;; Keywords: convenience, emulations
;; Package-Requires: ((emacs "30.1") (yasnippet "0.14.0"))
;; URL: https://github.com/MiniApollo/snippy

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Tests for Snippy.el.  These tests are AI generated.

;; To run (with yasnippet installed in your Emacs config directory):
;; emacs -batch -f package-initialize -l snippy.el -l test/snippy-tests.el -f ert-run-tests-batch-and-exit
;;
;; Or point -L at a directory containing yasnippet.el:
;; emacs -batch -L /path/to/yasnippet -L . -l test/snippy-tests.el -f ert-run-tests-batch-and-exit
;;
;; The tests never touch your real snippet directory or global state:
;; snippet files are written to temporary directories, and the caches and
;; package data are let-bound per test.
;;
;; The install/update tests need `git' and are skipped without it.  The
;; LSP fix tests load the built-in Eglot and are skipped if it is missing.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'snippy)

(declare-function eglot--snippet-expansion-fn "eglot")

;;; Fixtures & Helpers

(defvar snippy-tests--mock-package-json
  '((engines . ((vscode . "^1.20.0")))
    (contributes . ((snippets . [((language . "javascript") (path . "./snippets/javascript.json"))
                                 ((language . ["typescript" "tsx"]) (path . "./snippets/typescript.json"))]))))
  "Mock representation of parsed package.json.")

(defvar snippy-tests--mock-js-snippets
  '(("Console log" . ((prefix . "clg")
                      (body . ["console.log($1);"])
                      (description . "Log to console")))
    ("Arrow Function" . ((prefix . ["afn" "arrow"])
                         (body . "const $1 = () => { $2 }"))))
  "Mock parsed snippets file data.")

(defmacro snippy-tests--with-snippet-dir (files &rest body)
  "Run BODY with a temporary snippet repo containing FILES.
FILES is an alist of (RELATIVE-PATH . CONTENT).  The repo root is bound
to `root'.  The snippet cache and package data are fresh for BODY, so
tests never see each other's state."
  (declare (indent 1))
  `(ert-with-temp-directory root
     (let ((snippy-install-dir root)
           (snippy-source '("unused" . "snips"))
           (snippy--file-cache (make-hash-table :test 'equal))
           (snippy--language-cache (make-hash-table :test 'equal))
           (snippy--package-json-content nil))
       (make-directory (expand-file-name "snips" root) t)
       (dolist (file ,files)
         (let ((path (expand-file-name (car file) (expand-file-name "snips" root))))
           (make-directory (file-name-directory path) t)
           (with-temp-file path (insert (cdr file)))))
       ,@body)))

(defmacro snippy-tests--in-mode (mode &rest body)
  "Run BODY in a temp buffer whose `major-mode' is MODE.
Only the variable is set, so no mode hooks or tree-sitter grammars run."
  (declare (indent 1))
  `(with-temp-buffer
     (setq-local major-mode ,mode)
     ,@body))

(defun snippy-tests--expand (body)
  "Expand VS Code snippet BODY in a temp buffer and return the buffer text."
  (with-temp-buffer
    (yas-minor-mode 1)
    (snippy-expand-snippet (list (cons 'body body)))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun snippy-tests--choices (body)
  "Expand BODY and return the list of choices passed to `yas-choose-value'.
The prompt is replaced by a stub that picks the first choice."
  (let (seen)
    (cl-letf (((symbol-function 'yas-choose-value)
               (lambda (choices) (setq seen choices) (car choices))))
      (snippy-tests--expand body))
    seen))

(defmacro snippy-tests--with-caches (&rest body)
  "Run BODY with fresh, empty snippet caches."
  `(let ((snippy--file-cache (make-hash-table :test 'equal))
         (snippy--language-cache (make-hash-table :test 'equal))
         (snippy--package-json-content nil))
     ,@body))

(defun snippy-tests--git (dir &rest args)
  "Run git with ARGS in DIR, signalling an error on failure."
  (let ((default-directory (file-name-as-directory dir)))
    (with-temp-buffer
      (unless (zerop (apply #'call-process "git" nil t nil
                            "-c" "user.name=Test" "-c" "user.email=test@example.com"
                            args))
        (error "git %S failed: %s" args (buffer-string))))))

(defun snippy-tests--candidate (snippets prefix &optional n)
  "Return the Nth (default 0) candidate equal to PREFIX computed from SNIPPETS."
  (with-temp-buffer
    (setq snippy--merged-snippets snippets)
    (snippy--compute-candidates)
    (nth (or n 0) (cl-remove-if-not (lambda (c) (string= c prefix))
                                    snippy--computed-candidates))))

;;; 1. Setup & Directories

(ert-deftest snippy-tests-get-snippet-dir ()
  "`snippy--get-snippet-dir' joins the install dir and source name."
  (let ((snippy-install-dir "/tmp/emacs-snippets")
        (snippy-source '("http://github.com" . "my-snippets")))
    (should (string= (snippy--get-snippet-dir) "/tmp/emacs-snippets/my-snippets"))))

(ert-deftest snippy-tests-get-snippet-dir-nil-install-dir ()
  "A nil `snippy-install-dir' falls back to `user-emacs-directory'."
  (let ((snippy-install-dir nil)
        (user-emacs-directory "/tmp/emacs.d/")
        (snippy-source '("http://github.com" . "my-snippets")))
    (should (string= (snippy--get-snippet-dir) "/tmp/emacs.d/my-snippets"))))

(ert-deftest snippy-tests-clear-caches ()
  "`snippy--clear-caches' empties both caches and forgets package.json."
  (snippy-tests--with-caches
    (puthash "file" '(data) snippy--file-cache)
    (puthash '("lang") '(merged . candidates) snippy--language-cache)
    (setq snippy--package-json-content '((engines)))
    (snippy--clear-caches)
    (should (zerop (hash-table-count snippy--file-cache)))
    (should (zerop (hash-table-count snippy--language-cache)))
    (should-not snippy--package-json-content)))

(ert-deftest snippy-tests-install-clone-and-pull ()
  "Installing clones the repo; running again pulls and clears the caches."
  (skip-unless (executable-find "git"))
  (ert-with-temp-directory root
    (let ((upstream (expand-file-name "upstream" root))
          (inhibit-message t))
      (make-directory upstream)
      (snippy-tests--git upstream "init" "-q")
      (with-temp-file (expand-file-name "package.json" upstream) (insert "{}"))
      (snippy-tests--git upstream "add" ".")
      (snippy-tests--git upstream "commit" "-q" "-m" "init")
      (snippy-tests--with-caches
        (let ((snippy-install-dir (expand-file-name "install" root))
              (snippy-source (cons upstream "snips")))
          ;; Clone (synchronous)
          (puthash "stale" '(x) snippy--file-cache)
          (snippy-install-or-update-snippets)
          (should (file-exists-p (expand-file-name "snips/package.json"
                                                   snippy-install-dir)))
          (should (zerop (hash-table-count snippy--file-cache)))
          ;; Pull (asynchronous): caches are cleared when git finishes
          (puthash "stale" '(x) snippy--file-cache)
          (snippy-install-or-update-snippets)
          (with-timeout (10 (ert-fail "git pull did not finish"))
            (while (> (hash-table-count snippy--file-cache) 0)
              (accept-process-output nil 0.05)))
          (should-not (get-buffer " *snippy-git-pull*")))))))

(ert-deftest snippy-tests-install-clone-failure ()
  "A failed clone reports the error and leaves the caches alone."
  (skip-unless (executable-find "git"))
  (ert-with-temp-directory root
    (snippy-tests--with-caches
      (let ((snippy-install-dir root)
            (snippy-source (cons (expand-file-name "does-not-exist" root) "snips"))
            (messages nil))
        (puthash "kept" '(x) snippy--file-cache)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          (snippy-install-or-update-snippets))
        (should (cl-some (lambda (m) (string-prefix-p "Git clone failed" m)) messages))
        (should (gethash "kept" snippy--file-cache))))))

;;; 2. package.json & Engine Version

(ert-deftest snippy-tests-clean-version ()
  "`snippy--clean-version' strips ^ and ~ and tolerates nil."
  (should (string= (snippy--clean-version "^1.53.0") "1.53.0"))
  (should (string= (snippy--clean-version "~1.2.0") "1.2.0"))
  (should (string= (snippy--clean-version "1.11.0") "1.11.0"))
  (should-not (snippy--clean-version nil)))

(defun snippy-tests--engine-warnings (package-json)
  "Return the snippy warnings issued for PACKAGE-JSON."
  (let ((snippy--package-json-content package-json)
        (warnings nil))
    (cl-letf (((symbol-function 'lwarn)
               (lambda (type _level message &rest _args)
                 (when (eq type 'snippy) (push message warnings)))))
      (snippy--check-engine-version))
    warnings))

(ert-deftest snippy-tests-check-engine-version ()
  "The engine check warns only for missing or too old versions."
  (should-not (snippy-tests--engine-warnings '((engines . ((vscode . "^1.20.0"))))))
  (should (snippy-tests--engine-warnings '((engines . ((vscode . "^1.0.0"))))))
  (should (snippy-tests--engine-warnings '((engines . ((vscode . nil))))))
  (should (snippy-tests--engine-warnings nil)))

(ert-deftest snippy-tests-get-package-data ()
  "package.json is parsed, JSON null becomes nil, and the engine is checked."
  (snippy-tests--with-snippet-dir
      '(("package.json" . "{\"engines\": {\"vscode\": null}, \"contributes\": {\"snippets\": []}}"))
    (let ((warned nil))
      (cl-letf (((symbol-function 'lwarn)
                 (lambda (&rest _) (setq warned t))))
        (snippy--get-package-data))
      (should (assq 'engines snippy--package-json-content))
      (should-not (alist-get 'vscode (alist-get 'engines snippy--package-json-content)))
      (should warned))))

(ert-deftest snippy-tests-get-package-data-missing ()
  "A missing package.json signals a `user-error'."
  (snippy-tests--with-snippet-dir nil
    (should-error (snippy--get-package-data) :type 'user-error)))

;;; 3. Language Mapping

(ert-deftest snippy-tests-get-vscode-language-name ()
  "Major modes resolve to their VS Code languages."
  (let ((snippy-emacs-to-vscode-lang-alist '((js-mode "javascript" "jsdoc")
                                             (python-ts-mode "python" "pydoc"))))
    (snippy-tests--in-mode 'js-mode
      (should (equal (snippy--get-vscode-language-name) '("javascript" "jsdoc"))))
    (snippy-tests--in-mode 'python-ts-mode
      (should (equal (snippy--get-vscode-language-name) '("python" "pydoc"))))
    (snippy-tests--in-mode 'special-mode
      (should-not (snippy--get-vscode-language-name)))))

(ert-deftest snippy-tests-update-buffer-language ()
  "Buffer language is the mode's languages followed by the global ones."
  (let ((snippy-emacs-to-vscode-lang-alist '((js-mode "javascript" "jsdoc")))
        (snippy-global-languages '("global1" "global2")))
    (snippy-tests--in-mode 'js-mode
      (snippy--update-buffer-language)
      (should (equal snippy--buffer-language
                     '("javascript" "jsdoc" "global1" "global2"))))))

(ert-deftest snippy-tests-unmapped-mode-fallback ()
  "Unmapped modes get only the global languages."
  (let ((snippy-emacs-to-vscode-lang-alist nil))
    (let ((snippy-global-languages nil))
      (snippy-tests--in-mode 'special-mode
        (snippy--update-buffer-language)
        (should-not snippy--buffer-language)))
    (let ((snippy-global-languages '("global")))
      (snippy-tests--in-mode 'special-mode
        (snippy--update-buffer-language)
        (should (equal snippy--buffer-language '("global")))))))

;;; 4. Snippet Paths

(ert-deftest snippy-tests-get-all-paths-for-language ()
  "Languages match single strings, arrays and symbols."
  (let ((data (alist-get 'snippets (alist-get 'contributes snippy-tests--mock-package-json))))
    (should (equal (snippy--get-all-paths-for-language data "tsx") '("./snippets/typescript.json")))
    (should (equal (snippy--get-all-paths-for-language data "javascript") '("./snippets/javascript.json")))
    (should (equal (snippy--get-all-paths-for-language data 'javascript) '("./snippets/javascript.json")))))

(ert-deftest snippy-tests-empty-language-path-tolerance ()
  "Empty or missing package data yields no paths instead of an error."
  (should-not (snippy--get-all-paths-for-language [] "javascript"))
  (should-not (snippy--get-all-paths-for-language nil "python")))

(ert-deftest snippy-tests-current-language-path-dedup ()
  "A file listed under several of the buffer's languages is returned once."
  (let ((snippy--package-json-content
         '((contributes . ((snippets . [((language . ["csharp" "cs"])
                                         (path . "./snippets/csharp.json"))]))))))
    (with-temp-buffer
      (setq snippy--buffer-language '("csharp" "cs"))
      (should (equal (snippy--get-current-language-path) '("./snippets/csharp.json"))))))

;;; 5. Loading Snippet Files

(defconst snippy-tests--repo-files
  '(("package.json" . "{\"engines\": {\"vscode\": \"^1.20.0\"},
  \"contributes\": {\"snippets\": [
    {\"language\": [\"markdown\", \"global\"], \"path\": \"./snippets/md.json\"},
    {\"language\": \"markdown\", \"path\": \"./snippets/broken.json\"},
    {\"language\": \"markdown\", \"path\": \"./snippets/missing.json\"}]}}")
    ("snippets/md.json" . "{
  \"Link\": {\"prefix\": \"link\", \"body\": \"[${1:text}](${2:url})\", \"description\": null},
  \"Code\": {\"prefix\": [\"code\", \"c\"], \"body\": [\"`$1`\"]}}")
    ("snippets/broken.json" . "{ this is not json"))
  "A small snippet repo with a null value, a broken file and a missing file.")

(ert-deftest snippy-tests-refresh-snippets ()
  "Refreshing loads each file once and skips broken and missing files."
  (snippy-tests--with-snippet-dir snippy-tests--repo-files
    (snippy--get-package-data)
    (let ((snippy-emacs-to-vscode-lang-alist '((text-mode "markdown")))
          (snippy-global-languages '("global"))
          (inhibit-message t))
      (snippy-tests--in-mode 'text-mode
        (snippy-refresh-snippets)
        ;; md.json is listed under both languages but merged once
        (should (= (length snippy--merged-snippets) 2))
        (should (assq 'Link snippy--merged-snippets))
        ;; JSON null is parsed as nil, not :null
        (should-not (alist-get 'description (alist-get 'Link snippy--merged-snippets)))
        ;; link, code and c
        (should (= (length snippy--computed-candidates) 3))))))

(ert-deftest snippy-tests-refresh-uses-cache ()
  "Parsed files and merged languages are reused until the caches are cleared."
  (snippy-tests--with-snippet-dir snippy-tests--repo-files
    (snippy--get-package-data)
    (let ((snippy-emacs-to-vscode-lang-alist '((text-mode "markdown")))
          (snippy-global-languages nil)
          (inhibit-message t))
      (snippy-tests--in-mode 'text-mode
        (snippy-refresh-snippets)
        ;; Changing the file on disk has no effect while it is cached
        (with-temp-file (expand-file-name "snips/snippets/md.json" root)
          (insert "{}"))
        (snippy-refresh-snippets)
        (should (= (length snippy--merged-snippets) 2))
        ;; The language cache alone still serves the old merge
        (clrhash snippy--file-cache)
        (snippy-refresh-snippets)
        (should (= (length snippy--merged-snippets) 2))
        ;; Clearing every cache forces a fresh disk read
        (snippy--clear-caches)
        (snippy-refresh-snippets)
        (should (= (length snippy--merged-snippets) 0))
        (should-not snippy--computed-candidates)))))

(ert-deftest snippy-tests-refresh-shares-language-cache ()
  "Buffers with the same languages share one merged list and candidate list."
  (snippy-tests--with-snippet-dir snippy-tests--repo-files
    (snippy--get-package-data)
    (let ((snippy-emacs-to-vscode-lang-alist '((text-mode "markdown")
                                               (org-mode "markdown")))
          (snippy-global-languages nil)
          (inhibit-message t)
          first-merged first-candidates)
      (snippy-tests--in-mode 'text-mode
        (snippy-refresh-snippets)
        (setq first-merged snippy--merged-snippets
              first-candidates snippy--computed-candidates))
      (snippy-tests--in-mode 'org-mode
        (snippy-refresh-snippets)
        (should (eq snippy--merged-snippets first-merged))
        (should (eq snippy--computed-candidates first-candidates)))
      (should (= (hash-table-count snippy--language-cache) 1)))))

(ert-deftest snippy-tests-refresh-interactive-clears-caches ()
  "Calling `snippy-refresh-snippets' interactively rereads files from disk."
  (snippy-tests--with-snippet-dir snippy-tests--repo-files
    (snippy--get-package-data)
    (let ((snippy-emacs-to-vscode-lang-alist '((text-mode "markdown")))
          (snippy-global-languages nil)
          (inhibit-message t))
      (snippy-tests--in-mode 'text-mode
        (snippy-refresh-snippets)
        (with-temp-file (expand-file-name "snips/snippets/md.json" root)
          (insert "{}"))
        (call-interactively #'snippy-refresh-snippets)
        (should (= (length snippy--merged-snippets) 0))))))

;;; 6. Finding Snippets

(ert-deftest snippy-tests-find-snippet-by-prefix ()
  "Prefixes match single strings and array elements."
  (let ((snippy--merged-snippets snippy-tests--mock-js-snippets))
    (should (equal (car (snippy--find-snippet-by-prefix "clg")) "Console log"))
    (should (equal (car (snippy--find-snippet-by-prefix "arrow")) "Arrow Function"))
    (should-not (snippy--find-snippet-by-prefix "invalid"))))

(ert-deftest snippy-tests-expand-by-prefix ()
  "`snippy-expand' expands the snippet with the given prefix."
  (with-temp-buffer
    (setq-local snippy-minor-mode t)
    (setq snippy--merged-snippets snippy-tests--mock-js-snippets)
    (snippy-expand "clg")
    (should (string= (buffer-string) "console.log();"))
    (should yas-minor-mode)))

(ert-deftest snippy-tests-expand-unknown-prefix ()
  "`snippy-expand' signals a `user-error' for an unknown prefix."
  (with-temp-buffer
    (setq-local snippy-minor-mode t)
    (setq snippy--merged-snippets snippy-tests--mock-js-snippets)
    (should (string-match-p "No snippet"
                            (cadr (should-error (snippy-expand "nope")
                                                :type 'user-error))))))

(ert-deftest snippy-tests-expand-requires-minor-mode ()
  "`snippy-expand' refuses to run when `snippy-minor-mode' is off."
  (with-temp-buffer
    (setq snippy--merged-snippets snippy-tests--mock-js-snippets)
    (should (string-match-p "not enabled"
                            (cadr (should-error (snippy-expand "clg")
                                                :type 'user-error))))))

;;; 7. Transformation: Basics

(ert-deftest snippy-tests-transform-choices ()
  "Choices become a `yas-choose-value' field."
  (should (string= (snippy-transform-snippet-body "${1|one,two,three|}")
                   "${1:$$(yas-choose-value '(\"one\" \"two\" \"three\"))}")))

(ert-deftest snippy-tests-transform-choice-escapes ()
  "Escaped commas stay in a choice; whitespace around choices is trimmed."
  (should (string= (snippy-transform-snippet-body "${1|a\\,b,c|}")
                   "${1:$$(yas-choose-value '(\"a,b\" \"c\"))}"))
  (should (string= (snippy-transform-snippet-body "${1|x, y ,z|}")
                   "${1:$$(yas-choose-value '(\"x\" \"y\" \"z\"))}"))
  (should (equal (snippy-tests--choices "${1|a\\,b,c|}") '("a,b" "c"))))

(ert-deftest snippy-tests-choice-only-spaces-kept ()
  "A choice of only spaces is kept (markdown task list)."
  (should (equal (snippy-tests--choices "[${1| ,x|}]") '(" " "x")))
  (should (string= (snippy-transform-snippet-body "${1| ,x|}")
                   "${1:$$(yas-choose-value '(\" \" \"x\"))}"))
  ;; Empty choices are still dropped
  (should (equal (snippy-tests--choices "[${1|a,,b,|}]") '("a" "b"))))

(ert-deftest snippy-tests-choice-special-characters ()
  "Yasnippet and Elisp syntax in choices reaches `yas-choose-value' literally."
  (should (equal (snippy-tests--choices "${1|a$b,{x},`y`,c\\\\d,e\\|f,\"q\"|}")
                 '("a$b" "{x}" "`y`" "c\\d" "e|f" "\"q\""))))

(ert-deftest snippy-tests-transform-drops-transforms ()
  "Placeholder and variable transforms are dropped, keeping the field or value."
  (should (string= (snippy-transform-snippet-body "${1:foo} ${1/(.*)/${1:/upcase}/g}")
                   "${1:foo} $1"))
  (should (string= (snippy-transform-snippet-body "${1/a\\/b/c/}") "$1"))
  (with-temp-buffer
    (setq buffer-file-name "/tmp/main.js")
    (unwind-protect
        (should (string= (snippy-transform-snippet-body "${TM_FILENAME/(.*)\\..+$/$1/}")
                         "main.js"))
      (setq buffer-file-name nil))))

(ert-deftest snippy-tests-replace-matches ()
  "`snippy--replace-matches' passes every group and inserts literally."
  (should (string= (snippy--replace-matches
                    "\\(a\\)\\|\\(b\\)"
                    (lambda (m a b) (format "[%s|%s|%s]" m a b))
                    "xaby")
                   "x[a|a|nil][b|nil|b]y"))
  ;; Backslashes in the replacement are not treated as group references
  (should (string= (snippy--replace-matches "a" (lambda (_) "\\1") "xa") "x\\1")))

(ert-deftest snippy-tests-transform-placeholder-dedup ()
  "Repeated placeholders become mirrors of the first one."
  (should (string= (snippy-transform-snippet-body "${1:foo} bar $1")
                   "${1:foo} bar $1"))
  ;; Bare ${N} becomes $N
  (should (string= (snippy-transform-snippet-body "${1} ${2}") "$1 $2"))
  (should (string= (snippy-transform-snippet-body "${1:foo} -> ${1:bar} -> $1")
                   "${1:foo} -> $1 -> $1")))

(ert-deftest snippy-tests-transform-mixed-syntax ()
  "Variables, placeholders and choices are transformed together."
  (with-temp-buffer
    (let ((expected (format "fn ${1:name}(${2:$$(yas-choose-value '(\"a\" \"b\"))}) {\n\t%s\n\treturn $1;\n}"
                            (buffer-name))))
      (should (string= (snippy-transform-snippet-body
                        "fn ${1:name}(${2|a,b|}) {\n\t$TM_FILENAME\n\treturn $1;\n}")
                       expected)))))

;;; 8. Transformation: Backticks

(ert-deftest snippy-tests-transform-escapes-backticks ()
  "Backticks are escaped so Yasnippet does not evaluate them."
  (should (string= (snippy-transform-snippet-body "`${1}` $0") "\\`$1\\` $0"))
  (should (string= (snippy-transform-snippet-body "console.log(`${1:value}`);")
                   "console.log(\\`${1:value}\\`);")))

(ert-deftest snippy-tests-expand-backticks ()
  "Snippets with backticks expand to literal backticks (markdown code, code block)."
  (should (string= (snippy-tests--expand "`${1:x}` $0") "`x` "))
  (should (string= (snippy-tests--expand ["```${1:language}" "$0" "```"])
                   "```language\n\n```")))

;;; 9. Transformation: Variables & Defaults

(ert-deftest snippy-tests-transform-variables ()
  "Known variables are substituted in $VAR and ${VAR} form."
  (with-temp-buffer
    (setq buffer-file-name "/home/user/project/src/main.js")
    (should (string= (snippy-transform-snippet-body "$TM_FILENAME_BASE") "main"))
    (should (string= (snippy-transform-snippet-body "${TM_FILENAME}") "main.js"))
    (setq buffer-file-name nil))
  (should (string-match-p "\\`[0-9]\\{4\\}\\'" (snippy-transform-snippet-body "$CURRENT_YEAR"))))

(ert-deftest snippy-tests-transform-variable-defaults ()
  "Empty or unknown variables fall back to their default."
  (with-temp-buffer
    ;; No region: TM_SELECTED_TEXT is empty
    (should (string= (snippy-transform-snippet-body "${TM_SELECTED_TEXT:fallback}") "fallback"))
    (should (string= (snippy-transform-snippet-body "${UNKNOWN_VAR:bar}") "bar"))
    ;; Empty value without a default stays empty
    (should (string= (snippy-transform-snippet-body "[$TM_SELECTED_TEXT]") "[]"))
    ;; Unknown without a default is left alone
    (should (string= (snippy-transform-snippet-body "$UNKNOWN_VAR") "$UNKNOWN_VAR"))))

(ert-deftest snippy-tests-transform-variable-uses-value-over-default ()
  "A non-empty value wins over the default."
  (with-temp-buffer
    (transient-mark-mode 1)
    (insert "selected")
    (set-mark (point-min))
    (activate-mark)
    (should (string= (snippy-transform-snippet-body "${TM_SELECTED_TEXT:fallback}") "selected"))))

(ert-deftest snippy-tests-transform-nested-default ()
  "A placeholder nested in a variable default survives (quarto link snippet)."
  (with-temp-buffer
    (should (string= (snippy-transform-snippet-body
                      "[${TM_SELECTED_TEXT:${1:text}}](https://${2:link})$0")
                     "[${1:text}](https://${2:link})$0")))
  (should (string= (snippy-tests--expand "[${TM_SELECTED_TEXT:${1:text}}](https://${2:link})$0")
                   "[text](https://link)")))

;;; 10. Variable Values

(ert-deftest snippy-tests-variable-value-no-file ()
  "Without a file, file variables fall back to the buffer name or empty string."
  (with-temp-buffer
    (should (string= (snippy--get-variable-value "TM_FILENAME") (buffer-name)))
    (should (string= (snippy--get-variable-value "TM_FILENAME_BASE") (buffer-name)))
    (should (string= (snippy--get-variable-value "TM_FILEPATH") ""))
    (should (string= (snippy--get-variable-value "RELATIVE_FILEPATH") ""))))

(ert-deftest snippy-tests-variable-value-lines ()
  "Line variables report the current line."
  (with-temp-buffer
    (insert "Line 1\nLine 2\nLine 3")
    (goto-char (point-min))
    (forward-line 1)
    (should (string= (snippy--get-variable-value "TM_LINE_INDEX") "1"))
    (should (string= (snippy--get-variable-value "TM_LINE_NUMBER") "2"))
    (should (string= (snippy--get-variable-value "TM_CURRENT_LINE") "Line 2"))))

(ert-deftest snippy-tests-variable-value-workspace ()
  "Workspace variables and RELATIVE_FILEPATH use the project root."
  (with-temp-buffer
    (setq buffer-file-name "/home/user/project/src/main.js")
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _) '(transient . "/home/user/project/"))))
      (should (string= (snippy--get-variable-value "RELATIVE_FILEPATH") "src/main.js"))
      (should (string= (snippy--get-variable-value "WORKSPACE_NAME") "project"))
      (should (string= (snippy--get-variable-value "WORKSPACE_FOLDER") "/home/user/project")))
    (setq buffer-file-name nil)))

(ert-deftest snippy-tests-variable-value-dates-and-randoms ()
  "Dates, timestamps and random values have the formats the spec requires."
  (should (string-match-p "\\`[0-9]\\{2\\}\\'" (snippy--get-variable-value "CURRENT_DATE")))
  (should (string-match-p "\\`[0-9]\\{2\\}\\'" (snippy--get-variable-value "CURRENT_HOUR")))
  (should (string-match-p "\\`[0-9]+\\'" (snippy--get-variable-value "CURRENT_SECONDS_UNIX")))
  (should (string-match-p "\\`[0-9]\\{6\\}\\'" (snippy--get-variable-value "RANDOM")))
  (should (string-match-p "\\`[0-9a-f]\\{6\\}\\'" (snippy--get-variable-value "RANDOM_HEX")))
  (should (string-match-p
           "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'"
           (snippy--get-variable-value "UUID")))
  (should-not (snippy--get-variable-value "NOT_A_VARIABLE")))

(ert-deftest snippy-tests-variable-value-comments ()
  "Comment variables follow the buffer's comment syntax."
  (let ((inhibit-message t))
    (with-temp-buffer
      (c-mode)
      (should (string= (snippy--get-variable-value "LINE_COMMENT") "//"))
      (should (string= (snippy--get-variable-value "BLOCK_COMMENT_START") "/*"))
      (should (string= (snippy--get-variable-value "BLOCK_COMMENT_END") "*/")))
    (with-temp-buffer
      (emacs-lisp-mode)
      (should (string= (snippy--get-variable-value "LINE_COMMENT") ";"))
      (should (string= (snippy--get-variable-value "BLOCK_COMMENT_END") "")))
    (with-temp-buffer
      ;; CSS has block comments only
      (css-mode)
      (should-not (snippy--get-variable-value "LINE_COMMENT"))
      (should (string= (snippy--get-variable-value "BLOCK_COMMENT_START") "/*"))
      (should (string= (snippy-transform-snippet-body "${LINE_COMMENT:/* x */}")
                       "/* x */")))))

(ert-deftest snippy-tests-comment-syntax-p ()
  "`snippy--comment-syntax-p' uses the current buffer's syntax table."
  (with-temp-buffer
    (c-mode)
    (should (snippy--comment-syntax-p "//"))
    (should (snippy--comment-syntax-p "/*")))
  (with-temp-buffer
    (emacs-lisp-mode)
    (should-not (snippy--comment-syntax-p "//"))
    (should-not (snippy--comment-syntax-p "/*"))))

;;; 11. Completion Candidates

(ert-deftest snippy-tests-capf-candidates ()
  "Every prefix becomes a candidate carrying its snippet's properties."
  (with-temp-buffer
    (setq snippy--merged-snippets snippy-tests--mock-js-snippets)
    (snippy--compute-candidates)
    (should (= (length snippy--computed-candidates) 3)) ; clg, afn, arrow
    (let ((clg (cl-find "clg" snippy--computed-candidates :test #'string=)))
      (should (string= (get-text-property 0 'snippy-name clg) "Console log"))
      (should (string= (get-text-property 0 'snippy-desc clg) "Log to console"))
      (should (get-text-property 0 'snippy-snippet clg)))))

(ert-deftest snippy-tests-capf-same-prefix-kept ()
  "Different snippets sharing a prefix both stay; true duplicates go."
  (with-temp-buffer
    (setq snippy--merged-snippets '((A . ((prefix . "link") (body . "A")))
                                    (B . ((prefix . "link") (body . "B")))
                                    (C . ((prefix . ["dup" "dup"]) (body . "C")))))
    (snippy--compute-candidates)
    (should (= (cl-count "link" snippy--computed-candidates :test #'string=) 2))
    (should (= (cl-count "dup" snippy--computed-candidates :test #'string=) 1))))

(ert-deftest snippy-tests-capf-annotations-and-kind ()
  "Annotations show the snippet name; the kind is `snippet'."
  (let ((annot (plist-get snippy--capf-properties :annotation-function))
        (kind (plist-get snippy--capf-properties :company-kind)))
    (should (string= (funcall annot (propertize "clg" 'snippy-name "Console Log"))
                     "  Console Log"))
    (should (string= (funcall annot "clg") "  Snippet"))
    (should (eq (funcall kind "clg") 'snippet))))

(ert-deftest snippy-tests-doc-buffer ()
  "The doc buffer shows the body and, when present, the description."
  (unwind-protect
      (progn
        (with-current-buffer
            (snippy--doc-buffer (propertize "x" 'snippy-snippet '((body . ["line 1" "line 2"]))
                                            'snippy-desc "Describes it"))
          (should (string-match-p "line 1\nline 2" (buffer-string)))
          (should (string-match-p "Describes it" (buffer-string))))
        ;; A nil description (e.g. JSON null) must not error
        (with-current-buffer
            (snippy--doc-buffer (propertize "x" 'snippy-snippet '((body . "body"))
                                            'snippy-desc nil))
          (should (string-match-p "body" (buffer-string)))
          (should-not (string-match-p "----" (buffer-string)))))
    (when (get-buffer "*snippy-doc*")
      (kill-buffer "*snippy-doc*"))))

(ert-deftest snippy-tests-capf-bounds ()
  "`snippy-capf' completes the prefix before point, special characters included."
  (with-temp-buffer
    (setq-local snippy-minor-mode t)
    (setq snippy--computed-candidates (list "!cdr" "clg"))
    (insert "(foo !cd")
    (let ((result (snippy-capf)))
      (should (= (nth 0 result) 6))
      (should (= (nth 1 result) (point)))
      (should (eq (nth 2 result) snippy--computed-candidates))
      (should (eq (plist-get (nthcdr 3 result) :exclusive) 'no)))))

(ert-deftest snippy-tests-capf-inactive ()
  "`snippy-capf' returns nil without the minor mode or candidates."
  (with-temp-buffer
    (setq snippy--computed-candidates (list "clg"))
    (should-not (snippy-capf)))
  (with-temp-buffer
    (setq-local snippy-minor-mode t)
    (should-not (snippy-capf))
    ;; Interactive use reports that nothing matched
    (should-error (snippy-capf t) :type 'user-error)))

;;; 12. Completion Exit

(defconst snippy-tests--same-prefix-snippets
  '((Markdown . ((prefix . "link") (body . "[${1:text}](${2:url})")))
    (Quarto . ((prefix . "link") (body . "[${1:text}](https://${2:link})"))))
  "Two snippets sharing a prefix, as in markdown.json and quarto.json.")

(defun snippy-tests--exit (cand status)
  "Insert CAND into a buffer, run the exit function with STATUS, return the text."
  (with-temp-buffer
    (setq snippy--merged-snippets snippy-tests--same-prefix-snippets)
    (insert (substring-no-properties cand))
    (funcall (plist-get snippy--capf-properties :exit-function) cand status)
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest snippy-tests-exit-expands-chosen-candidate ()
  "Each same-prefix candidate expands its own snippet."
  (let ((results (list (snippy-tests--exit
                        (snippy-tests--candidate snippy-tests--same-prefix-snippets "link" 0)
                        'finished)
                       (snippy-tests--exit
                        (snippy-tests--candidate snippy-tests--same-prefix-snippets "link" 1)
                        'finished))))
    (should (member "[text](url)" results))
    (should (member "[text](https://link)" results))))

(ert-deftest snippy-tests-exit-status ()
  "Every exit status expands, including `exact'.
With the default completion UI, completing \"for\" when \"fori\" also
exists gives `exact', and the snippet should still expand."
  (let ((cand (snippy-tests--candidate snippy-tests--same-prefix-snippets "link")))
    (dolist (status '(finished sole exact))
      (should-not (string= (snippy-tests--exit cand status) "link")))))

(ert-deftest snippy-tests-exit-without-properties ()
  "Without text properties the exit function falls back to a prefix lookup."
  (should (string= (snippy-tests--exit "link" 'finished) "[text](url)"))
  ;; Unknown prefix: nothing is deleted
  (should (string= (snippy-tests--exit "zzz" 'finished) "zzz")))

;;; 13. LSP Snippet Fix

(ert-deftest snippy-tests-lsp-wrap-expansion-fn ()
  "The wrapper transforms string snippets and passes everything else through."
  (let* ((calls nil)
         (wrapped (snippy--wrap-eglot-expansion-fn
                   (lambda (&rest args) (push args calls)))))
    (funcall wrapped "`${1:x}` ${1:y}" 10 20)
    (should (equal (car calls) '("\\`${1:x}\\` $1" 10 20)))
    (funcall wrapped 'not-a-string)
    (should (equal (car calls) '(not-a-string))))
  ;; No expansion function (Yasnippet missing): stays nil
  (should-not (snippy--wrap-eglot-expansion-fn nil)))

(ert-deftest snippy-tests-lsp-fix-mode ()
  "The mode advises Eglot's expansion function and removes the advice again."
  (skip-unless (require 'eglot nil t))
  (unwind-protect
      (progn
        (snippy-fix-lsp-snippet-mode 1)
        (should (advice-member-p #'snippy--wrap-eglot-expansion-fn
                                 'eglot--snippet-expansion-fn))
        (with-temp-buffer
          (funcall (eglot--snippet-expansion-fn) "`${1:x}` ${1:y}$0")
          (should (string= (buffer-substring-no-properties (point-min) (point-max))
                           "`x` x")))
        (snippy-fix-lsp-snippet-mode -1)
        (should-not (advice-member-p #'snippy--wrap-eglot-expansion-fn
                                     'eglot--snippet-expansion-fn)))
    (snippy-fix-lsp-snippet-mode -1)))

(ert-deftest snippy-tests-lsp-fix-leaves-yasnippet-alone ()
  "Snippy's own and plain Yasnippet expansions are not transformed by the fix."
  (skip-unless (require 'eglot nil t))
  (unwind-protect
      (progn
        (snippy-fix-lsp-snippet-mode 1)
        (should (string= (snippy-tests--expand "`${1:x}` $0") "`x` "))
        ;; Plain Yasnippet still evaluates backticks
        (with-temp-buffer
          (yas-minor-mode 1)
          (yas-expand-snippet "`(+ 1 2)`")
          (should (string= (buffer-string) "3"))))
    (snippy-fix-lsp-snippet-mode -1)))

;;; 14. Minor Mode Lifecycle

(ert-deftest snippy-tests-minor-mode-toggle ()
  "Enabling loads snippets; disabling clears the buffer's state."
  (let ((snippy--package-json-content snippy-tests--mock-package-json)
        (snippy-emacs-to-vscode-lang-alist '((js-mode "javascript" "jsdoc"))))
    (cl-letf (((symbol-function 'snippy-refresh-snippets)
               (lambda ()
                 (snippy--update-buffer-language)
                 (setq snippy--merged-snippets snippy-tests--mock-js-snippets))))
      (snippy-tests--in-mode 'js-mode
        (snippy-minor-mode 1)
        (should snippy-minor-mode)
        (should (equal snippy--buffer-language '("javascript" "jsdoc")))
        (should snippy--merged-snippets)
        (snippy-minor-mode -1)
        (should-not snippy-minor-mode)
        (should-not snippy--buffer-language)
        (should-not snippy--merged-snippets)))))

(ert-deftest snippy-tests-minor-mode-missing-package-json ()
  "Without package.json the mode stays off instead of erroring."
  (snippy-tests--with-snippet-dir nil
    (let ((inhibit-message t))
      (snippy-tests--in-mode 'js-mode
        (snippy-minor-mode 1)
        (should-not snippy-minor-mode)))))

(ert-deftest snippy-tests-turn-on ()
  "The global mode enables snippy in content buffers and mapped modes only."
  ;; Load the modes so `derived-mode-p' knows their parents.
  (require 'conf-mode)
  (require 'dired)
  (let ((snippy-emacs-to-vscode-lang-alist '((special-mode "special")))
        (enabled nil))
    (cl-letf (((symbol-function 'snippy-minor-mode)
               (lambda (&rest _) (setq enabled t))))
      (dolist (case '((emacs-lisp-mode . t)    ; prog-mode
                      (text-mode . t)
                      (conf-unix-mode . t)
                      (special-mode . t)       ; listed in the alist
                      (fundamental-mode . nil)
                      (dired-mode . nil)))
        (setq enabled nil)
        (snippy-tests--in-mode (car case)
          (snippy--turn-on))
        (should (eq enabled (cdr case)))))))

(ert-deftest snippy-tests-turn-on-skips-enabled-buffers ()
  "Buffers that already have snippy enabled are not re-initialized."
  (let ((enabled nil))
    (cl-letf (((symbol-function 'snippy-minor-mode)
               (lambda (&rest _) (setq enabled t))))
      (snippy-tests--in-mode 'text-mode
        (setq-local snippy-minor-mode t)
        (snippy--turn-on))
      (should-not enabled))))

;;; 15. Escapes
;; VS Code escapes $, } and \ with a backslash, and variable values are
;; plain text.  Expansions here should match what VS Code inserts.

(defun snippy-tests--expand-in-file (body file)
  "Expand VS Code snippet BODY in a temp buffer visiting FILE; return the text."
  (with-temp-buffer
    (setq buffer-file-name file)
    (unwind-protect
        (progn
          (yas-minor-mode 1)
          (snippy-expand-snippet (list (cons 'body body)))
          (buffer-substring-no-properties (point-min) (point-max)))
      (set-buffer-modified-p nil)
      (setq buffer-file-name nil))))

(ert-deftest snippy-tests-escaped-variable ()
  "An escaped \\$VAR stays literal instead of being substituted."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/main.js")
    (unwind-protect
        (should (string= (snippy-transform-snippet-body "\\$TM_FILENAME") "\\$TM_FILENAME"))
      (setq buffer-file-name nil)))
  (should (string= (snippy-tests--expand-in-file "\\$TM_FILENAME ${TM_FILENAME}" "/tmp/main.js")
                   "$TM_FILENAME main.js")))

(ert-deftest snippy-tests-escaped-backslash-before-variable ()
  "An escaped backslash before a variable does not escape the variable.
VS Code inserts a backslash followed by the value."
  (should (string= (snippy-tests--expand-in-file "\\\\$TM_FILENAME" "/tmp/main.js")
                   "\\main.js"))
  ;; Escaped backslash, then escaped $: the variable stays literal
  (should (string= (snippy-tests--expand-in-file "\\\\\\$TM_FILENAME" "/tmp/main.js")
                   "\\$TM_FILENAME")))

(ert-deftest snippy-tests-escaped-brace-in-repeated-field ()
  "An escaped \\} does not end a placeholder, even when it is repeated."
  (should (string= (snippy-transform-snippet-body "${1:a\\}b} ${1:a\\}b}")
                   "${1:a\\}b} $1"))
  (should (string= (snippy-tests--expand "${1:a\\}b} ${1:a\\}b}") "a}b a}b")))

(ert-deftest snippy-tests-escaped-variable-values ()
  "Variable values are escaped so they are inserted literally."
  (let ((kill-ring nil)
        (interprogram-paste-function nil))
    (kill-new "a `b` $1 } \\x")
    (should (string= (snippy-transform-snippet-body "$CLIPBOARD")
                     "a \\`b\\` \\$1 \\} \\\\x"))
    ;; Inside a field: no Elisp evaluation, no extra field, no early close
    (should (string= (snippy-tests--expand "x ${1:$CLIPBOARD} y")
                     "x a `b` $1 } \\x y"))))

(ert-deftest snippy-tests-escaped-defaults-not-escaped ()
  "Defaults are snippet syntax and keep their fields; only values are escaped."
  (with-temp-buffer
    (should (string= (snippy-transform-snippet-body "${TM_SELECTED_TEXT:${1:text}}")
                     "${1:text}"))))

(ert-deftest snippy-tests-backslashes-like-vscode ()
  "Backslashes expand as in VS Code."
  ;; Escaped backslash
  (should (string= (snippy-tests--expand "a\\\\b") "a\\b"))
  ;; Backslash before an ordinary character is literal
  (should (string= (snippy-tests--expand "a\\xb") "a\\xb"))
  ;; Backslash before a backtick is literal, and the backtick is not evaluated
  (should (string= (snippy-tests--expand "\\`") "\\`")))

(ert-deftest snippy-tests-backslash-before-yasnippet-escapes ()
  "A backslash before { ( ) \" ' is kept, as in VS Code."
  (should (string= (snippy-tests--expand "\\left\\{ $1 \\right\\\\\\}")
                   "\\left\\{  \\right\\}"))
  (should (string= (snippy-tests--expand "print(\"\\($1)\");") "print(\"\\()\");"))
  (should (string= (snippy-tests--expand "s = \"a\\\"b\\'c\";") "s = \"a\\\"b\\'c\";"))
  ;; An escaped backslash stays one backslash
  (should (string= (snippy-tests--expand "a\\\\{b") "a\\{b"))
  ;; Inside fields and choices too
  (should (string= (snippy-tests--expand "<${1:\\(x\\)}>") "<\\(x\\)>"))
  (should (equal (snippy-tests--choices "${1|\\(a\\),b|}") '("\\(a\\)" "b"))))

(ert-deftest snippy-tests-repeated-placeholder-expansion ()
  "Repeated placeholders all show the first default, as in VS Code."
  (should (string= (snippy-tests--expand "${1:foo} ${1:bar}") "foo foo")))

(ert-deftest snippy-tests-no-elisp-from-snippets ()
  "`$(' in a snippet is literal text and never runs Elisp."
  (let ((ran nil))
    (cl-letf (((symbol-function 'snippy-tests--evil) (lambda () (setq ran t) "x")))
      (should (string= (snippy-tests--expand "<${1:$$(snippy-tests--evil)}>")
                       "<$$(snippy-tests--evil)>"))
      (should (string= (snippy-tests--expand "<${1:${2:$(snippy-tests--evil)}}>")
                       "<$(snippy-tests--evil)>"))
      (should (string= (snippy-tests--expand "echo $(pwd) ${1:x};") "echo $(pwd) x;"))
      (should (string= (snippy-tests--expand "\\$(a)") "$(a)"))
      (should (equal (snippy-tests--choices "${1|$(pwd),b|}") '("$(pwd)" "b")))
      ;; Text that looks like a generated choice field is still escaped.
      (should (string= (snippy-tests--expand
                        "<${1:$$(yas-choose-value (snippy-tests--evil))}>")
                       "<$$(yas-choose-value (snippy-tests--evil))>"))
      ;; Yasnippet also runs `$ (' and `$$ (' with whitespace before the paren.
      (should (string= (snippy-tests--expand "<${1:$ (snippy-tests--evil)}>")
                       "<$ (snippy-tests--evil)>"))
      (should (string= (snippy-tests--expand "<${1:$$ (snippy-tests--evil)}>")
                       "<$$ (snippy-tests--evil)>"))
      (should (string= (snippy-tests--expand "<${1:$$\n(snippy-tests--evil)}>")
                       "<$$\n(snippy-tests--evil)>"))
      (should-not ran))))

;;; 16. Limitations
;; Deliberate differences from VS Code.  These tests pin the current
;; behavior so it doesn't change by accident.

(ert-deftest snippy-tests-limit-choice-empty-until-visited ()
  "A choice field stays empty until it is visited.
VS Code shows the first option right away."
  (should (string= (snippy-tests--expand "border: ${1:1px} ${2|solid,dashed|};")
                   "border: 1px ;")))

(ert-deftest snippy-tests-limit-unknown-variable-literal ()
  "An unknown variable without a default is inserted as literal text.
VS Code would turn it into a placeholder holding its name."
  (should (string= (snippy-tests--expand "$FOO") "$FOO")))

(ert-deftest snippy-tests-limit-variable-in-variable-default ()
  "A variable inside a variable's default is not resolved.
VS Code would insert the inner variable's value."
  (with-temp-buffer
    (should (string= (snippy-transform-snippet-body
                      "${TM_SELECTED_TEXT:$TM_LINE_NUMBER}")
                     "$TM_LINE_NUMBER"))))

(provide 'snippy-tests)
;;; snippy-tests.el ends here
