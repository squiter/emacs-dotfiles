;;; init-prog.el --- Programming Stuff
;;
;; Copyright (C) 2015 Brunno dos Santos <emacs at brunno dot me>
;;
;; Author: Brunno dos Santos @squiter
;; URL: http://github.com/squiter/dotfiles
;;
;; This file is NOT part of GNU Emacs.
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; See <http://www.gnu.org/licenses/> for a copy of the GNU General
;; Public License.
;;
;;; Commentary:
;;
;; I'm trying to keep stuff simpler in this Emacs configuration, so
;; I'll try to keep all my programming stuff in a single file

;;; Code:

;; lisp stuff
(use-package adjust-parens
  :hook (emacs-lisp-mode . adjust-parens-mode)
  :hook (clojure-mode . adjust-parens-mode))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package emacs
  :ensure nil
  :custom

  ;; Should use:
  ;; (mapc #'treesit-install-language-grammar (mapcar #'car treesit-language-source-alist))
  ;; at least once per installation or while changing this list
  (treesit-language-source-alist
   '((heex "https://github.com/phoenixframework/tree-sitter-heex")
     (elixir "https://github.com/elixir-lang/tree-sitter-elixir")
     (go "https://github.com/tree-sitter/tree-sitter-go")
     (gomod "https://github.com/camdencheek/tree-sitter-go-mod")
     (spicedb "https://github.com/authzed/tree-sitter-spicedb")
     (rego "https://github.com/FallenAngel97/tree-sitter-rego")
     (proto "https://github.com/coder3101/tree-sitter-proto")))

  (major-mode-remap-alist
   '((elixir-mode . elixir-ts-mode))))

(use-package eglot
  :ensure nil
  :config
    (setf (alist-get '(elixir-mode elixir-ts-mode heex-ts-mode)
                   eglot-server-programs
                   nil nil #'equal)
          (eglot-alternatives '(("dexter" "lsp"))))

    ;; SpiceDB ships its own language server (stdio by default)
    (add-to-list 'eglot-server-programs '(spicedb-ts-mode "spicedb" "lsp"))

    ;; Buf ships a protobuf language server (stdio)
    (add-to-list 'eglot-server-programs '(protobuf-ts-mode "buf" "lsp" "serve"))

    ;; Regal provides the Rego language server (stdio)
    (add-to-list 'eglot-server-programs
                 '((rego-ts-mode :language-id "rego") "regal" "language-server"))

    (setq-default eglot-workspace-configuration
                  '(:dexter (:workspaceSymbols (:minQueryLength 0)))))

(defun my-eglot-format-before-save ()
  (when (eglot-managed-p)
    (eglot-format-buffer)))

(defun my-go-bin-dir ()
  "Ask whichever `go' is on PATH (mise, homebrew...) where `go install' puts binaries."
  (when (executable-find "go")
    (let ((gobin (string-trim (shell-command-to-string "go env GOBIN")))
          (gopath (string-trim (shell-command-to-string "go env GOPATH"))))
      (cond ((not (string-empty-p gobin)) gobin)
            ((not (string-empty-p gopath))
             ;; GOPATH may be a list; take the first entry
             (expand-file-name "bin" (car (split-string gopath path-separator))))))))

(defun my-go-add-bin-to-path ()
  "Make tools installed with `go install' (e.g. gopls) visible to Emacs."
  (let ((dir (my-go-bin-dir)))
    (when (and dir (file-directory-p dir) (not (member dir exec-path)))
      (add-to-list 'exec-path dir t)
      (setenv "PATH" (concat (getenv "PATH") path-separator dir)))))

(defun my-go-setup ()
  (my-go-add-bin-to-path)
  (add-hook 'before-save-hook #'my-eglot-format-before-save -10 t)
  (eglot-ensure))



(use-package go-ts-mode
  :ensure nil
  :mode (("\\.go\\'" . go-ts-mode)
         ("/go\\.mod\\'" . go-mod-ts-mode))
  :hook (go-ts-mode . my-go-setup))

(defun my-elixir-setup ()
  (dolist (sym '((">=" . ?\u2265)
                 ("<=" . ?\u2264)
                 ("!=" . ?\u2260)
                 ("==" . ?\u2A75)
                 ("=~" . ?\u2245)
                 ("<-" . ?\u2190)
                 ("->" . ?\u2192)
                 ("|>" . ?\u25B7)))
    (push sym prettify-symbols-alist))
  (prettify-symbols-mode 1)
  ;; Buffer-local, so it doesn't run in every buffer on save
  (add-hook 'before-save-hook #'my-eglot-format-before-save -10 t)
  (eglot-ensure))

(use-package elixir-ts-mode
  :ensure nil                           ; built-in since Emacs 30
  :hook (elixir-ts-mode . my-elixir-setup))

(use-package exunit
  :hook (elixir-ts-mode . exunit-mode)

  :bind
  (:map elixir-ts-mode-map
        ("C-c , a" . exunit-verify-all)
        ("C-c , A" . exunit-verify-all-in-umbrella)
        ("C-c , s" . exunit-verify-single)
        ("C-c , v" . exunit-verify)
        ("C-c , r" . exunit-rerun)
        ("C-c , f" . exunit-toggle-file-and-test)))

;; SpiceDB schemas (.zed)
;; Grammar: M-x treesit-install-language-grammar RET spicedb
;; LSP:     brew install authzed/tap/spicedb  (provides `spicedb lsp')
(require 'treesit)                      ; `treesit-font-lock-rules' isn't autoloaded

(defvar spicedb-ts-mode-indent-offset 4
  "Indentation offset for `spicedb-ts-mode'.")

(defvar spicedb-ts-mode--syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?' "\"" table)
    table)
  "Syntax table for `spicedb-ts-mode'.")

(defvar spicedb-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'spicedb
   :feature 'comment
   '((comment) @font-lock-comment-face
     (caveat_comment) @font-lock-comment-face)

   :language 'spicedb
   :feature 'keyword
   '(["definition" "caveat" "permission" "relation" "use" "self"
      "partial" "import" "expiration" "and" "with"]
     @font-lock-keyword-face
     (use_flag name: (identifier) @font-lock-keyword-face))

   :language 'spicedb
   :feature 'string
   '((string_literal) @font-lock-string-face
     (caveat_string) @font-lock-string-face)

   :language 'spicedb
   :feature 'type
   '((type_identifier) @font-lock-type-face
     (permission_type_annotation (identifier) @font-lock-type-face)
     (partial_reference name: (identifier) @font-lock-type-face)
     (cel_type_identifier) @font-lock-type-face)

   :language 'spicedb
   :feature 'definition
   '((relation name: (field_identifier) @font-lock-variable-name-face)
     (permission name: (method_identifier) @font-lock-function-name-face)
     (caveat_definition name: (func_identifier) @font-lock-function-name-face)
     (cel_variable_identifier) @font-lock-variable-name-face)

   :language 'spicedb
   :feature 'builtin
   '(["nil" "*"] @font-lock-constant-face
     ["any" "all"] @font-lock-builtin-face)

   :language 'spicedb
   :feature 'property
   '((field_identifier) @font-lock-property-use-face
     (method_identifier) @font-lock-function-call-face)

   :language 'spicedb
   :feature 'operator
   '(["|" "+" "-" "&" "#" "->" "..." "="] @font-lock-operator-face)

   :language 'spicedb
   :feature 'bracket
   '(["(" ")" "<" ">" "{" "}"] @font-lock-bracket-face)

   :language 'spicedb
   :feature 'delimiter
   '(["," ":" "." ";"] @font-lock-delimiter-face))
  "Tree-sitter font-lock settings for `spicedb-ts-mode'.")

(defvar spicedb-ts-mode--indent-rules
  `((spicedb
     ((node-is "}") parent-bol 0)
     ((parent-is "object_definition") parent-bol spicedb-ts-mode-indent-offset)
     ((parent-is "partial_definition") parent-bol spicedb-ts-mode-indent-offset)
     ((parent-is "caveat_definition") parent-bol spicedb-ts-mode-indent-offset)
     ((parent-is "caveat_expr") grand-parent spicedb-ts-mode-indent-offset)
     ((parent-is "source_file") column-0 0)
     (catch-all parent-bol spicedb-ts-mode-indent-offset)))
  "Tree-sitter indent rules for `spicedb-ts-mode'.")

(define-derived-mode spicedb-ts-mode prog-mode "SpiceDB"
  "Major mode for SpiceDB schema (.zed) files, powered by tree-sitter."
  :syntax-table spicedb-ts-mode--syntax-table
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip (rx "//" (* (syntax whitespace))))
  ;; `spicedb lsp' / `zed' format with tabs
  (setq-local indent-tabs-mode t)
  (setq-local tab-width spicedb-ts-mode-indent-offset)
  (when (treesit-ready-p 'spicedb)
    (treesit-parser-create 'spicedb)
    (setq-local treesit-font-lock-settings spicedb-ts-mode--font-lock-settings)
    (setq-local treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string type)
                  (builtin property)
                  (operator bracket delimiter)))
    (setq-local treesit-simple-indent-rules spicedb-ts-mode--indent-rules)
    (setq-local treesit-defun-type-regexp
                (rx bos (or "object_definition" "partial_definition" "caveat_definition") eos))
    (setq-local treesit-defun-name-function
                (lambda (node)
                  (treesit-node-text (treesit-node-child-by-field-name node "name") t)))
    (setq-local treesit-simple-imenu-settings
                '(("Definition" "\\`object_definition\\'" nil nil)
                  ("Caveat" "\\`caveat_definition\\'" nil nil)))
    (treesit-major-mode-setup)))

(add-to-list 'auto-mode-alist '("\\.zed\\'" . spicedb-ts-mode))

(defun my-spicedb-setup ()
  (when (executable-find "spicedb")
    (eglot-ensure)))

(add-hook 'spicedb-ts-mode-hook #'my-spicedb-setup)

;; OPA policies (.rego)
;; Grammar: M-x treesit-install-language-grammar RET rego
;; LSP:     brew install regal  (provides `regal language-server')
(defvar rego-ts-mode-indent-offset 4
  "Indentation offset for `rego-ts-mode'.")

(defvar rego-ts-mode--syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?# "<" table)
    (modify-syntax-entry ?\n ">" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?` "\"" table)
    table)
  "Syntax table for `rego-ts-mode'.")

(defvar rego-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'rego
   :feature 'comment
   '((comment) @font-lock-comment-face)

   :language 'rego
   :feature 'keyword
   '([(package) (import) (as) (default) (if) (else) (contains)
      (some) (every) (in) (not) (and) (or) (with)] @font-lock-keyword-face)

   :language 'rego
   :feature 'string
   '((string) @font-lock-string-face)

   :language 'rego
   :feature 'definition
   '((rule_head (var) @font-lock-function-name-face))

   :language 'rego
   :feature 'function
   '((expr_call func_name: (fn_name) @font-lock-function-call-face))

   :language 'rego
   :feature 'constant
   '([(boolean) "null"] @font-lock-constant-face)

   :language 'rego
   :feature 'number
   '((number) @font-lock-number-face)

   :language 'rego
   :feature 'builtin
   '(((var) @font-lock-builtin-face
      (:match "\\`\\(?:input\\|data\\)\\'" @font-lock-builtin-face)))

   :language 'rego
   :feature 'operator
   '([(assignment_operator) (assignment) (unification)
      (bool_operator) (arith_operator) (bin_operator)] @font-lock-operator-face)

   :language 'rego
   :feature 'bracket
   '([(open_paren) (close_paren) (open_bracket) (close_bracket)
      (open_curly) (close_curly)] @font-lock-bracket-face)

   :language 'rego
   :feature 'delimiter
   '(["," ":" "." ";"] @font-lock-delimiter-face))
  "Tree-sitter font-lock settings for `rego-ts-mode'.")

(defvar rego-ts-mode--indent-rules
  `((rego
     ((parent-is "raw_string") no-indent 0)
     ((node-is ,(rx bos (or "close_curly" "close_bracket" "close_paren") eos))
      parent-bol 0)
     ((parent-is ,(rx bos (or "source_file" "module" "policy") eos)) column-0 0)
     ((parent-is ,(rx bos (or "query" "fn_args" "rule_args") eos)) parent-bol 0)
     (catch-all parent-bol rego-ts-mode-indent-offset)))
  "Tree-sitter indent rules for `rego-ts-mode'.")

(defun rego-ts-mode--defun-name (node)
  "Return the name of rule NODE."
  (when-let* ((head (treesit-search-subtree node "\\`rule_head\\'" nil nil 1))
              (name (treesit-node-child head 0 t)))
    (treesit-node-text name t)))

(define-derived-mode rego-ts-mode prog-mode "Rego"
  "Major mode for OPA policy (.rego) files, powered by tree-sitter."
  :syntax-table rego-ts-mode--syntax-table
  (setq-local comment-start "# ")
  (setq-local comment-end "")
  (setq-local comment-start-skip (rx (+ "#") (* (syntax whitespace))))
  ;; `opa fmt' and Regal use tabs.
  (setq-local indent-tabs-mode t)
  (setq-local tab-width rego-ts-mode-indent-offset)
  (when (treesit-ready-p 'rego)
    (treesit-parser-create 'rego)
    (setq-local treesit-font-lock-settings rego-ts-mode--font-lock-settings)
    (setq-local treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string)
                  (constant number builtin function)
                  (operator bracket delimiter)))
    (setq-local treesit-simple-indent-rules rego-ts-mode--indent-rules)
    (setq-local treesit-defun-type-regexp "\\`rule\\'")
    (setq-local treesit-defun-name-function #'rego-ts-mode--defun-name)
    (setq-local treesit-simple-imenu-settings
                '(("Rule" "\\`rule\\'" nil rego-ts-mode--defun-name)))
    (treesit-major-mode-setup)))

(add-to-list 'auto-mode-alist '("\\.rego\\'" . rego-ts-mode))

(defun my-rego-setup ()
  (when (executable-find "regal")
    (eglot-ensure)))

(add-hook 'rego-ts-mode-hook #'my-rego-setup)

;; Protocol Buffers (.proto)
;; Grammar: M-x treesit-install-language-grammar RET proto
;; LSP:     brew install bufbuild/buf/buf  (provides `buf lsp serve')
(defvar protobuf-ts-mode-indent-offset 2
  "Indentation offset for `protobuf-ts-mode' (matches `buf format').")

(defvar protobuf-ts-mode--syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?' "\"" table)
    table)
  "Syntax table for `protobuf-ts-mode'.")

(defvar protobuf-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'proto
   :feature 'comment
   '((comment) @font-lock-comment-face)

   :language 'proto
   :feature 'keyword
   '(["syntax" "edition" "package" "import" "option" "public" "weak"
      "message" "enum" "service" "rpc" "returns" "stream" "oneof" "map"
      "extend" "extensions" "group" "reserved" "to" "max"
      "optional" "repeated" "required" "export" "local"]
     @font-lock-keyword-face)

   :language 'proto
   :feature 'string
   '((string) @font-lock-string-face
     (reserved_identifier) @font-lock-string-face)

   :language 'proto
   :feature 'escape
   :override t
   '((escape_sequence) @font-lock-escape-face)

   :language 'proto
   :feature 'definition
   '((message_name) @font-lock-type-face
     (enum_name) @font-lock-type-face
     (service_name) @font-lock-type-face
     (rpc_name) @font-lock-function-name-face
     (package (full_ident) @font-lock-constant-face)
     (enum_field (identifier) @font-lock-constant-face)
     (field (identifier) @font-lock-variable-name-face)
     (map_field (identifier) @font-lock-variable-name-face)
     (oneof_field (identifier) @font-lock-variable-name-face)
     (oneof (identifier) @font-lock-type-face))

   :language 'proto
   :feature 'type
   '([(type) (key_type)] @font-lock-builtin-face
     (message_or_enum_type) @font-lock-type-face
     (extend (full_ident) @font-lock-type-face))

   :language 'proto
   :feature 'property
   '((option (identifier) @font-lock-property-use-face)
     (option (full_ident) @font-lock-property-use-face)
     (field_option (identifier) @font-lock-property-use-face)
     (field_option (full_ident) @font-lock-property-use-face)
     (enum_value_option (identifier) @font-lock-property-use-face)
     (enum_value_option (full_ident) @font-lock-property-use-face)
     (block_lit (identifier) @font-lock-property-use-face))

   :language 'proto
   :feature 'constant
   '([(true) (false)] @font-lock-constant-face
     (constant (full_ident) @font-lock-constant-face))

   :language 'proto
   :feature 'number
   '([(int_lit) (float_lit) (field_number)] @font-lock-number-face)

   :language 'proto
   :feature 'operator
   '(["=" "-" "+"] @font-lock-operator-face)

   :language 'proto
   :feature 'bracket
   '(["(" ")" "[" "]" "{" "}" "<" ">"] @font-lock-bracket-face)

   :language 'proto
   :feature 'delimiter
   '(["," ":" "." ";"] @font-lock-delimiter-face))
  "Tree-sitter font-lock settings for `protobuf-ts-mode'.")

(defvar protobuf-ts-mode--indent-rules
  `((proto
     ((node-is "}") parent-bol 0)
     ((and (parent-is "block_lit") (node-is ">")) parent-bol 0)
     ((node-is "]") parent-bol 0)
     ((parent-is ,(rx bos (or "message_body" "enum_body" "oneof" "service"
                              "rpc" "block_lit" "extend")
                      eos))
      parent-bol protobuf-ts-mode-indent-offset)
     ((parent-is "source_file") column-0 0)
     (catch-all parent-bol protobuf-ts-mode-indent-offset)))
  "Tree-sitter indent rules for `protobuf-ts-mode'.")

(defun protobuf-ts-mode--defun-name (node)
  "Return the name of the message/enum/service/rpc NODE."
  (when-let* ((name (treesit-search-subtree
                     node (rx bos (or "message_name" "enum_name"
                                      "service_name" "rpc_name")
                              eos)
                     nil nil 1)))
    (treesit-node-text name t)))

(defun protobuf-ts-mode--named-p (node)
  "Non-nil if NODE is named.
Needed because keyword tokens (\"message\", \"rpc\"...) share their
type with the nodes they introduce."
  (treesit-node-check node 'named))

(define-derived-mode protobuf-ts-mode prog-mode "Protobuf"
  "Major mode for Protocol Buffers (.proto) files, powered by tree-sitter."
  :syntax-table protobuf-ts-mode--syntax-table
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip (rx "//" (* (syntax whitespace))))
  ;; `buf format' uses 2 spaces
  (setq-local indent-tabs-mode nil)
  (when (treesit-ready-p 'proto)
    (treesit-parser-create 'proto)
    (setq-local treesit-font-lock-settings protobuf-ts-mode--font-lock-settings)
    (setq-local treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string type)
                  (constant escape number property)
                  (operator bracket delimiter)))
    (setq-local treesit-simple-indent-rules protobuf-ts-mode--indent-rules)
    (setq-local treesit-defun-type-regexp
                (cons (rx bos (or "message" "enum" "service" "rpc") eos)
                      #'protobuf-ts-mode--named-p))
    (setq-local treesit-defun-name-function #'protobuf-ts-mode--defun-name)
    (setq-local treesit-simple-imenu-settings
                '(("Message" "\\`message\\'" protobuf-ts-mode--named-p nil)
                  ("Enum" "\\`enum\\'" protobuf-ts-mode--named-p nil)
                  ("Service" "\\`service\\'" protobuf-ts-mode--named-p nil)
                  ("RPC" "\\`rpc\\'" protobuf-ts-mode--named-p nil)))
    (treesit-major-mode-setup)))

(add-to-list 'auto-mode-alist '("\\.proto\\'" . protobuf-ts-mode))

(defun my-protobuf-setup ()
  (when (executable-find "buf")
    (eglot-ensure)))

(add-hook 'protobuf-ts-mode-hook #'my-protobuf-setup)

(use-package fish-mode)

(use-package auto-highlight-symbol :hook (prog-mode . auto-highlight-symbol-mode))

(use-package envrc
  :hook (after-init . envrc-global-mode))

(use-package vterm
  :init
  (add-to-list 'exec-path "/opt/homebrew/bin")
  (add-to-list 'exec-path "/opt/homebrew/sbin"))

(use-package claude-code-ide
  :ensure (claude-code-ide :host github :repo "manzaltu/claude-code-ide.el" :rev :newest)
  :after vterm
  :bind ("C-c M-c" . claude-code-ide-menu)
  :init
  (define-advice claude-code-ide--create-terminal-session (:around (fn &rest args))
    "Teach claude-code to use the mise environment, when available"
    (let* ((mise-vars
            (when (and (executable-find "mise")
                       (or (locate-dominating-file default-directory "mise.toml")
                           (locate-dominating-file default-directory ".mise.toml")))
              (string-split
               (replace-regexp-in-string (rx bol "export" (+ space))
                                         ""
                                         (shell-command-to-string "mise env"))
               "\n"
               t)))
           (process-environment (append mise-vars process-environment)))
      (apply fn args)))
  
  :config
  (claude-code-ide-emacs-tools-setup))

;; Set JSON indentation to 2 spaces
(add-hook 'js-json-mode-hook
          (lambda ()
            (setq js-indent-level 2)))

(provide 'init-prog)
;; init-prog.el ends here
