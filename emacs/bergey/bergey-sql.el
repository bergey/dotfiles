(use-package sql
  :defer t
  :dash "PostgreSQL"
  :config
  ;; matches \set PROMPT1 '%`date +%H:%M:%S`%R%# ' in ~/.psqlrc
  (sql-set-product-feature 'postgres :prompt-regexp "^[_:[:alnum:]]*[=][#>] ")

  (setq sql-connection-alist
        '(
          (docker-localhost
           (sql-product 'postgres)
           (sql-user "postgres")
           (sql-database "postgres")
           (sql-server "localhost")
           (sql-port 5432))
          (delivery
           (sql-product 'postgres)
           (sql-user "bergey")
           (sql-database "delivery")
           (sql-server "localhost")
           (sql-port 15432)
           (sql-password "password"))
          (memex
           (sql-product 'postgres)
           (sql-database "memex")
           (sql-user "memex")
           (sql-password "memex")
           (sql-server "localhost")
           (sql-port 5432)
           )
          (memex-dev
           (sql-product 'postgres)
           (sql-database "memex-dev")
           (sql-user "memex")
           (sql-password "memex")
           (sql-server "localhost")
           (sql-port 5432)
           )
          (zotero
           (sql-product 'sqlite)
           (sql-database "~/Zotero/zotero.sqlite"))
          ))

  (defvar my-sql-replacements nil)
  (make-variable-buffer-local 'my-sql-replacements)

  (defun bergey/sql-send-buffer-replace ()
    (interactive)
    (let ((string (buffer-substring-no-properties (point-min) (point-max))))
      (while (string-match "[$][0-9]+" string)
        (let* ((placeholder (match-string 0 string))
               (replacement (or (cdr (assoc placeholder my-sql-replacements))
                                (read-string (format "Replacement for %s: " placeholder)))))
          (unless (assoc placeholder my-sql-replacements)
            (push (cons placeholder replacement) my-sql-replacements))
          (setq string (replace-regexp-in-string (regexp-quote placeholder) replacement string))))
      (sql-send-string string)))


  (defun bergey/sql-send-string-replace ()
    (interactive)
    ;; TODO handle \" in quoted strings
    (save-excursion
      (let* ((string (buffer-substring-no-properties
                      (progn (search-backward "\"") (forward-char) (point))
                      (progn (search-forward "\"") (backward-char) (point))))
             (sql-replacements nil))
        (while (string-match "[$][0-9]+" string)
          (let* ((placeholder (match-string 0 string))
                 (replacement (or (cdr (assoc placeholder sql-replacements))
                                  (read-string (format "Replacement for %s: " placeholder)))))
            (unless (assoc placeholder sql-replacements)
              (push (cons placeholder replacement) sql-replacements))
            (setq string (replace-regexp-in-string (regexp-quote placeholder) replacement string))))
        (sql-send-string string))))

  (define-key sql-interactive-mode-map (kbd "C-c C-w") nil)
  (define-key sql-interactive-mode-map (kbd "C-c C-x") nil)

  (add-hook 'sql-interactive-mode-hook #'monospace-mode)
  )

(provide 'bergey-sql)
