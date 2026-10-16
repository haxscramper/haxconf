;;; souffle-ts-mode.el --- Soufflé editing with Tree-sitter -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))

;;; Code:

(require 'treesit)

(defgroup souffle-ts nil
  "Editing Soufflé Datalog."
  :group 'languages)

(defcustom souffle-ts-mode-indent-offset 4
  "Number of spaces per indentation level."
  :type 'integer
  :safe #'natnump
  :group 'souffle-ts)

(defvar souffle-ts-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    table)
  "Syntax table for `souffle-ts-mode'.")

(defconst souffle-ts-mode--definition-regexp
  (regexp-opt
   '("relation_decl"
     "type_decl"
     "legacy_type_decl"
     "functor_decl"
     "component_decl"
     "component_init"
     "monotonic_rule"
     "subsumptive_rule"
     "fact"))
  "Node types treated as navigable definitions.")

(defun souffle-ts-mode--node-name (node)
  "Return a descriptive name for NODE."
  (let ((name-node
         (pcase (treesit-node-type node)
           ("relation_decl"
            (treesit-node-child-by-field-name node "head"))
           ((or "functor_decl" "component_init")
            (treesit-node-child-by-field-name node "name"))
           ("component_decl"
            (let ((type (treesit-node-child-by-field-name node "type")))
              (treesit-node-child-by-field-name type "name")))
           ("type_decl"
            (let ((type (treesit-node-child node 0 t)))
              (or (treesit-node-child-by-field-name type "left")
                  (treesit-node-child-by-field-name type "name"))))
           ("legacy_type_decl"
            (treesit-node-child-by-field-name node "subtype"))
           ((or "monotonic_rule" "subsumptive_rule" "fact")
            (let ((atom
                   (treesit-node-child-by-field-name
                    node
                    (pcase (treesit-node-type node)
                      ("monotonic_rule" "head")
                      ("subsumptive_rule" "subsumes")
                      ("fact" "atom")))))
              (when atom
                (treesit-node-child-by-field-name atom "relation")))))))
    (when name-node
      (treesit-node-text name-node t))))

(defun souffle-ts-mode--body-anchor (_node parent _bol)
  "Find the enclosing rule or aggregate for indentation below PARENT."
  (let ((ancestor parent))
    (while (and ancestor
                (not (member (treesit-node-type ancestor)
                             '("monotonic_rule"
                               "subsumptive_rule"
                               "aggregator"))))
      (setq ancestor (treesit-node-parent ancestor)))
    (if ancestor
        (save-excursion
          (goto-char (treesit-node-start ancestor))
          (back-to-indentation)
          (point))
      (save-excursion
        (goto-char (treesit-node-start parent))
        (back-to-indentation)
        (point)))))

(defvar souffle-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'souffle
   :feature 'comment
   '([(line_comment) (block_comment)] @font-lock-comment-face)

   :language 'souffle
   :feature 'string
   '((string) @font-lock-string-face)

   :language 'souffle
   :feature 'constant
   '([(number) (ipv4)] @font-lock-number-face
     [(bool) (nil) (anonymous)] @font-lock-constant-face)

   :language 'souffle
   :feature 'definition
   '((relation_decl
      head: (ident) @font-lock-function-name-face)
     (functor_decl
      name: (ident) @font-lock-function-name-face)
     (component_init
      name: (ident) @font-lock-variable-name-face)
     (component_type
      name: (ident) @font-lock-type-face)
     (adt
      left: (ident) @font-lock-type-face
      constructor: (ident) @font-lock-type-face)
     (subtype
      left: (ident) @font-lock-type-face)
     (type_record
      left: (ident) @font-lock-type-face)
     (type_synonym
      left: (ident) @font-lock-type-face)
     (type_union
      left: (ident) @font-lock-type-face)
     (legacy_bare_type_decl
      name: (ident) @font-lock-type-face))

   :language 'souffle
   :feature 'type
   '((primitive_type) @font-lock-type-face
     (attribute
      type: (qualified_name) @font-lock-type-face)
     (as
      type: (qualified_name) @font-lock-type-face)
     (subtype
      right: (qualified_name) @font-lock-type-face)
     (type_synonym
      right: (qualified_name) @font-lock-type-face)
     (type_union
      branch: (qualified_name) @font-lock-type-face)
     (functor_decl
      return: (qualified_name) @font-lock-type-face)
     (functor_decl
      type: (qualified_name) @font-lock-type-face)
     (adt_constructor
      constructor: (qualified_name) @font-lock-type-face))

   :language 'souffle
   :feature 'function
   '((atom
      relation: (qualified_name) @font-lock-function-call-face)
     (user_defined_functor
      name: (ident) @font-lock-function-call-face)
     (directive
      relation: (qualified_name) @font-lock-function-call-face))

   :language 'souffle
   :feature 'variable
   '((variable) @font-lock-variable-use-face
     (attribute
      var: (ident) @font-lock-variable-name-face)
     (directive
      key: (ident) @font-lock-property-name-face))

   :language 'souffle
   :feature 'builtin
   '((intrinsic_functor) @font-lock-builtin-face
     ["as" "contains" "match" "range"
      "count" "max" "mean" "min" "sum"] @font-lock-builtin-face)

   :language 'souffle
   :feature 'keyword
   '([".comp" ".decl" ".functor" ".init"
      ".input" ".limitsize" ".output" ".override"
      ".plan" ".pragma" ".printsize" ".type"
      ".number_type" ".symbol_type"
      "brie" "btree" "btree_delete" "choice-domain" "eqrel"
      "inline" "input" "magic" "no_inline" "no_magic"
      "output" "overridable" "override" "printsize" "stateful"]
     @font-lock-keyword-face
     ["#line"] @font-lock-preprocessor-face)

   :language 'souffle
   :feature 'operator
   '((binary_op operator: _ @font-lock-operator-face)
     (unary_op operator: _ @font-lock-operator-face)
     (comparison operator: _ @font-lock-operator-face)
     [":-" "<:" "=" "|" "!"] @font-lock-operator-face)

   :language 'souffle
   :feature 'bracket
   '(["(" ")" "[" "]" "{" "}"] @font-lock-bracket-face)

   :language 'souffle
   :feature 'delimiter
   '(["," "." ":" ";"] @font-lock-delimiter-face))
  "Tree-sitter highlighting rules for Soufflé.")

;;;###autoload
(defun souffle-ts-mode--rule-signature (node)
  "Return NODE's rule head, including arguments."
  (let ((index 0)
        (end (treesit-node-end node))
        child)
    (while (and (setq child (treesit-node-child node index))
                (not (equal (treesit-node-type child) ":-")))
      (setq index (1+ index)))
    (when child
      (setq end (treesit-node-start child)))
    (replace-regexp-in-string
     "[[:space:]]+" " "
     (string-trim
      (buffer-substring-no-properties
       (treesit-node-start node) end)))))


(define-derived-mode souffle-ts-mode prog-mode "Soufflé"
  "Major mode for Soufflé Datalog using Tree-sitter."
  :syntax-table souffle-ts-mode-syntax-table

  (unless (treesit-ready-p 'souffle)
    (user-error "The Soufflé Tree-sitter parser is not available"))

  (treesit-parser-create 'souffle)

  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "//+\\s-*\\|/\\*+\\s-*")
  (setq-local indent-tabs-mode nil)

  (setq-local treesit-font-lock-settings
              souffle-ts-mode--font-lock-settings)

  (setq-local treesit-font-lock-feature-list
              '((comment definition)
                (keyword string type)
                (builtin constant function variable)
                (operator bracket delimiter)))

  (setq-local treesit-simple-indent-rules
              `((souffle
                 ((parent-is "program") column-0 0)
                 ((node-is ,(regexp-opt '(")" "]" "}")))
                  parent-bol 0)
                 ((parent-is "component_decl")
                  parent-bol souffle-ts-mode-indent-offset)
                 ((parent-is ,(regexp-opt
                               '("conjunction" "disjunction")))
                  souffle-ts-mode--body-anchor
                  souffle-ts-mode-indent-offset)
                 ((parent-is ,(regexp-opt
                               '("monotonic_rule"
                                 "subsumptive_rule"
                                 "aggregator"
                                 "atom"
                                 "functor_call"
                                 "adt_constructor"
                                 "record_constructor"
                                 "relation_decl"
                                 "functor_decl"
                                 "type_record"
                                 "adt"
                                 "directive")))
                  parent-bol souffle-ts-mode-indent-offset)
                 (no-node parent-bol 0)
                 (catch-all parent-bol 0))))

  (setq-local treesit-defun-type-regexp
              souffle-ts-mode--definition-regexp)
  (setq-local treesit-defun-name-function
              #'souffle-ts-mode--node-name)

  (setq-local treesit-simple-imenu-settings
              '(("Relations" "\\`relation_decl\\'" nil
                 souffle-ts-mode--node-name)
                ("Types" "\\`\\(?:type_decl\\|legacy_type_decl\\)\\'" nil
                 souffle-ts-mode--node-name)
                ("Functors" "\\`functor_decl\\'" nil
                 souffle-ts-mode--node-name)
                ("Components" "\\`component_decl\\'" nil
                 souffle-ts-mode--node-name)
                ("Instances" "\\`component_init\\'" nil
                 souffle-ts-mode--node-name)
                ("Rules"
                 "\\`\\(?:monotonic_rule\\|subsumptive_rule\\)\\'"
                 nil souffle-ts-mode--rule-signature)))

  (treesit-major-mode-setup))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.dl\\'" . souffle-ts-mode))

(provide 'souffle-ts-mode)

;;; souffle-ts-mode.el ends here

