;;;  -*- lexical-binding: t; -*-

(defgroup sql-capitalize nil
  "Automatically capitalize SQL keywords while typing."
  :group 'sql
  :prefix "sql-capitalize-")

(defcustom sql-capitalize-keywords
  '("add" "all" "alter" "and" "any" "as" "asc" "between" "by" "cascade"
    "case" "cast" "check" "coalesce" "column" "commit" "constraint"
    "create" "cross" "current" "default" "delete" "desc" "distinct"
    "drop" "else" "end" "except" "exists" "explain" "false" "fetch"
    "first" "following" "foreign" "from" "full" "grant" "group"
    "having" "if" "ilike" "in" "index" "inner" "insert" "intersect"
    "into" "is" "join" "key" "lateral" "left" "like" "limit" "natural"
    "not" "null" "nullif" "nulls" "offset" "on" "only" "or" "order"
    "outer" "over" "partition" "preceding" "primary" "range"
    "recursive" "references" "rename" "replace" "restrict" "returning"
    "revoke" "right" "rollback" "row" "rows" "savepoint" "select"
    "set" "table" "temp" "temporary" "then" "to" "transaction" "true"
    "truncate" "unbounded" "union" "unique" "update" "using" "values"
    "view" "when" "where" "window" "with")
  "SQL keywords to capitalize, in lower case. Matching is case-insensitive;
a matched word is replaced by its upper-case form."
  :type '(repeat string)
  :group 'sql-capitalize)

(defcustom sql-capitalize-trigger-characters
  '(?\s ?\t ?\n ?, ?\( ?\) ?\; ?=)
  "Characters that trigger a keyword check when typed."
  :type '(repeat character)
  :group 'sql-capitalize)

(defun sql-capitalize--maybe-upcase ()
  "Upcase the word before point if it is a SQL keyword. Intended for
`post-command-hook'.  Only runs when the last input event is one of
`sql-capitalize-trigger-characters', and skips words inside strings and
comments."
  (when (and (characterp last-command-event)
             (memq last-command-event sql-capitalize-trigger-characters))
    (let ((end (1- (point)))) ; position of the delimiter
      (when (>= end (point-min))
        (save-excursion
          (goto-char end)
          (skip-syntax-backward "w_") ; word and symbol constituents
          (let ((beg (point)))
            (when (and (< beg end)
                       (not (nth 8 (syntax-ppss beg)))) ; string/comment
              (let ((word (buffer-substring-no-properties beg end)))
                (when (and (not (string= word (upcase word)))
                           (member (downcase word) sql-capitalize-keywords))
                  (upcase-region beg end))))))))))

;;;###autoload
(define-minor-mode sql-capitalize-mode
  "Minor mode that capitalizes SQL keywords as you type."
  :lighter " SQL^"
  (if sql-capitalize-mode
      (add-hook 'post-command-hook #'sql-capitalize--maybe-upcase nil t)
    (remove-hook 'post-command-hook #'sql-capitalize--maybe-upcase t)))

(provide 'sql-capitalize)
