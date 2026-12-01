;;; phye-init-fold.el --- Folding commands and ranges  -*- lexical-binding: t; -*-

;;; Commentary:
;; treesit-fold / treesit-fold-indicators setup plus custom fold-range
;; functions that keep the header/closing keywords of a block visible, and
;; a language-agnostic indent-based fold/unfold for buffers without a
;; tree-sitter parser (e.g. YAML inside a block scalar).

;;; Code:

(require 'outline)

(use-package
 treesit-fold
 :vc (:url "https://github.com/emacs-tree-sitter/treesit-fold" :rev newest)
 :defer t
 :custom (treesit-fold-line-count-show t))

(use-package
 treesit-fold-indicators
 :vc (:url "https://github.com/emacs-tree-sitter/treesit-fold" :rev newest))

;; Enable treesit-fold-mode in tree-sitter major modes that have fold ranges
;; defined in `treesit-fold-range-alist'.  The minor mode self-disables when
;; no tree-sitter parser is active in the buffer, so registering the hook
;; even without the grammar installed is a safe no-op.
(dolist (hook '(yaml-ts-mode-hook
                bash-ts-mode-hook
                go-ts-mode-hook
                python-ts-mode-hook
                json-ts-mode-hook))
  (add-hook hook #'treesit-fold-mode))

(defun phye/treesit-fold--child-of-types (node types)
  "Return the first direct child of NODE whose type is in TYPES."
  (seq-find (lambda (c) (member (treesit-node-type c) types))
            (treesit-node-children node)))

(defun phye/treesit-fold--range-between (node offset open-types close-types)
  "Build a fold range between two keyword children of NODE.
OPEN-TYPES is a list of child type strings marking the start keyword;
the fold begins at the end of the first match.  CLOSE-TYPES is a list
of child type strings marking the end keyword; the fold ends at the
start of the first match, or at the end of NODE when CLOSE-TYPES is
nil.  OFFSET is applied to the resulting range via
`treesit-fold--cons-add'.  Returns nil when the required children are
missing."
  (let ((open (phye/treesit-fold--child-of-types node open-types))
        (close (and close-types
                    (phye/treesit-fold--child-of-types node close-types))))
    (when (and open (or (null close-types) close))
      (let ((end-pos (if close
                         (treesit-node-start close)
                       (treesit-node-end node))))
        ;; If END-POS is preceded by (optional) trailing whitespace and
        ;; a newline, back up to the newline so the following line
        ;; (e.g. elif/else/fi/esac, or the next sibling clause) stays
        ;; on its own line even when folded.
        (save-excursion
          (goto-char end-pos)
          (skip-chars-backward " \t")
          (when (and (> (point) (point-min))
                     (eq (char-before) ?\n))
            (setq end-pos (1- (point)))))
        (treesit-fold--cons-add
         (cons (treesit-node-end open) end-pos)
         offset)))))

(defun phye/treesit-fold-bash-if-body (node offset)
  "Fold only the \"then\" body of a bash if_statement NODE.
Keeps the if/elif/else/fi lines visible.  OFFSET is forwarded to
`phye/treesit-fold--range-between'."
  (phye/treesit-fold--range-between
   node offset '("then") '("fi" "else_clause" "elif_clause")))

(defun phye/treesit-fold-bash-elif-body (node offset)
  "Fold only the \"then\" body of a bash elif_clause NODE.
An elif_clause has no `fi'/`else'/`elif' child (those are siblings
under the parent if_statement), so the fold extends to the end of the
elif_clause itself, which tree-sitter places right after the body's
last statement -- keeping the following keyword line visible.  OFFSET
is forwarded to `phye/treesit-fold--range-between'."
  (phye/treesit-fold--range-between node offset '("then") nil))

(defun phye/treesit-fold-bash-else-body (node offset)
  "Fold only the body of an else_clause NODE, keeping the `else' line visible.
OFFSET is forwarded to `phye/treesit-fold--range-between'."
  (phye/treesit-fold--range-between node offset '("else") nil))

(defun phye/treesit-fold-bash-case-body (node offset)
  "Fold only the body of a bash case_statement NODE.
Keeps the `case ... in' and `esac' lines visible.  OFFSET is forwarded
to `phye/treesit-fold--range-between'."
  (phye/treesit-fold--range-between node offset '("in") '("esac")))

(defun phye/treesit-fold--siblings (node)
  "Return NODE together with its siblings that can be folded at the same level.
Siblings are the children of NODE's parent that share NODE's type and start
column, so indentation-based grammars (YAML, JSON) fold a whole block at once.
NODE itself and any sibling that would fold nothing are excluded."
  (let* ((parent (treesit-node-parent node))
         (type (treesit-node-type node))
         (siblings (if parent
                       (let (acc)
                         (dotimes (i (treesit-node-child-count parent))
                           (push (treesit-node-child parent i) acc))
                         (nreverse acc))
                     (list node)))
         (column (save-excursion
                   (goto-char (treesit-node-start node))
                   (current-column))))
    (seq-filter
     (lambda (n)
       (and (equal type (treesit-node-type n))
            (save-excursion
              (goto-char (treesit-node-start n))
              (= column (current-column)))
            (treesit-fold--get-fold-range n)))
     siblings)))

(defun phye/treesit-fold--same-level-node ()
  "Return the foldable node whose level matches `point'.
Walk the ancestor chain of the smallest node at point and prefer the
innermost foldable node starting at point's column, so folding applies to
the line under point (YAML/JSON keys and sequence dashes) rather than to an
enclosing block.  If point sits on a leaf or comment, fall back to the
smallest enclosing foldable node."
  (let* ((column (save-excursion
                   (beginning-of-line)
                   (skip-chars-forward " \t")
                   (current-column)))
         (node (treesit-node-at (point)))
         (at-column nil) (enclosing nil) (n node))
    (while n
      (unless enclosing
        (when (treesit-fold--get-fold-range n)
          (setq enclosing n)))
      (when (and (treesit-fold--get-fold-range n)
                 (not at-column)
                 (save-excursion
                   (goto-char (treesit-node-start n))
                   (= column (current-column))))
        (setq at-column n))
      (setq n (treesit-node-parent n)))
    (or at-column enclosing)))

(defun phye/treesit-fold--same-level-nodes ()
  "Return the foldable nodes at point's level under the same parent."
  (when-let* ((node (phye/treesit-fold--same-level-node)))
    (phye/treesit-fold--siblings node)))

(defun treesit-fold-close-same-level ()
  "Fold every foldable sibling of the syntax node at point.
Siblings are nodes under the same parent sharing the current node's type
and start column, so YAML/JSON map or sequence entries at one level fold
together.  The node at point's indentation is used when present."
  (interactive)
  (treesit-fold--ensure-ts
    (dolist (node (phye/treesit-fold--same-level-nodes))
      (treesit-fold-close node))))

(defun treesit-fold-open-same-level ()
  "Unfold every folded sibling of the syntax node at point.
The complement of `treesit-fold-close-same-level'."
  (interactive)
  (treesit-fold--ensure-ts
    (dolist (node (phye/treesit-fold--same-level-nodes))
      (when-let* ((ov (treesit-fold-overlay-at node)))
        (delete-overlay ov)))))

;; {{ Indent-based folding
;; Language-agnostic folding by indentation, for text that has no tree-sitter
;; parser (e.g. YAML embedded in a `|-' block scalar, or plain indented text).

(defun phye/indent--column ()
  "Return the indentation column of the current line.
`skip-chars-forward' reads raw characters, so this is correct even when part
of the line is hidden by a fold."
  (save-excursion
    (beginning-of-line)
    (skip-chars-forward " \t")
    (current-column)))

(defun phye/indent--blank-p ()
  "Return non-nil when the current line contains only whitespace."
  (save-excursion
    (beginning-of-line)
    (skip-chars-forward " \t")
    (eolp)))

(defun phye/indent--parent-region (indent)
  "Return the region of lines sharing INDENT's parent block.
The region starts after the nearest preceding non-blank line indented
less than INDENT (or `point-min') and ends before the first following line
indented less than or equal to that parent's indentation (or `point-max')."
  (save-excursion
    (let ((beg (point-min)) (end (point-max)) (parent -1))
      (beginning-of-line)
      (while (and (= parent -1) (not (bobp)))
        (forward-line -1)
        (unless (phye/indent--blank-p)
          (let ((i (phye/indent--column)))
            (when (< i indent)
              (setq parent i)
              (forward-line 1)
              (setq beg (point))))))
      (goto-char beg)
      (while (and (not (eobp))
                  (or (phye/indent--blank-p)
                      (> (phye/indent--column) parent)))
        (forward-line 1))
      (setq end (point))
      (cons beg end))))

(defun phye/indent--fold-range (indent)
  "Return the cons (BEG . END) hidable range for the block nested under point.
INDENT is the indentation of the line at point.  BEG is the end of that line
\(so the line's text, e.g. a YAML key, stays visible) and END is the end of
the last nested line.  Return nil when the next non-blank line is not
indented deeper, i.e. the line is a leaf."
  (save-excursion
    (let ((beg (line-end-position))
          (last-nonblank nil)
          (seen-block nil))
      (forward-line 1)
      (catch 'done
        (while t
          (cond
           ((eobp) (throw 'done nil))
           ((phye/indent--blank-p)
            (forward-line 1))
           ((> (phye/indent--column) indent)
            (setq seen-block t)
            (setq last-nonblank (line-end-position))
            (forward-line 1))
           (t (throw 'done nil)))))
      (when seen-block
        (cons beg last-nonblank)))))

(defun phye/indent--next-line ()
  "Move to the start of the next line without honoring invisible text."
  (let ((end (line-end-position)))
    (if (< end (point-max))
        (goto-char (1+ end))
      (goto-char (point-max)))))

(defun phye/indent--map-same-level (fn)
  "Call FN at the first content character of every line in the same block.
Only lines at the current line's indentation, inside its parent region
\(see `phye/indent--parent-region'\), are visited; blank lines are skipped.
Lines are stepped by position so folded (invisible) blocks are still seen."
  (save-excursion
    (let* ((indent (phye/indent--column))
           (region (phye/indent--parent-region indent))
           (end (cdr region)))
      (goto-char (car region))
      (while (< (point) end)
        (unless (phye/indent--blank-p)
          (when (= (phye/indent--column) indent)
            (save-excursion
              (back-to-indentation)
              (funcall fn))))
        (phye/indent--next-line)))))

(defun phye/indent-fold-same-level ()
  "Fold every block at the current line's indentation in the same parent.
Lines without nested content are left visible, so YAML keys and sibling
entries stay shown while each nested body collapses."
  (interactive)
  (let ((indent (phye/indent--column)))
    (phye/indent--map-same-level
     (lambda ()
       (when-let* ((range (phye/indent--fold-range indent)))
         (outline-flag-region (car range) (cdr range) t))))))

(defun phye/indent-unfold-same-level ()
  "Unfold every block at the current line's indentation in the same parent.
The complement of `phye/indent-fold-same-level'."
  (interactive)
  (let* ((indent (phye/indent--column))
         (region (phye/indent--parent-region indent)))
    (remove-overlays (car region) (cdr region) 'invisible 'outline)))
;; }}

(with-eval-after-load 'treesit-fold
  (push '(block_sequence_item . treesit-fold-range-seq)
        (alist-get 'yaml-mode treesit-fold-range-alist))
  (push '(try_statement . treesit-fold-range-seq)
        (alist-get 'python-mode treesit-fold-range-alist))
  (push '(if_statement . treesit-fold-range-seq)
        (alist-get 'python-mode treesit-fold-range-alist))
  (push `(if_statement . ,#'phye/treesit-fold-bash-if-body)
        (alist-get 'bash-ts-mode treesit-fold-range-alist))
  (push `(case_statement . ,#'phye/treesit-fold-bash-case-body)
        (alist-get 'bash-ts-mode treesit-fold-range-alist))
  (push `(elif_clause . ,#'phye/treesit-fold-bash-elif-body)
        (alist-get 'bash-ts-mode treesit-fold-range-alist))
  (push `(else_clause . ,#'phye/treesit-fold-bash-else-body)
        (alist-get 'bash-ts-mode treesit-fold-range-alist)))

(provide 'phye-init-fold)
;;; phye-init-fold.el ends here
