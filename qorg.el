;;; qorg.el --- Local hybrid search over Org files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Pablo

;; Author: Pablo <contact@slashpablo.com>
;; URL: https://github.com/slashpablo/qorg
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Keywords: org, search, retrieval

;; This file is not part of GNU Emacs.

;; MIT License

;;; Commentary:

;; qorg indexes your Org files into a local SQLite database with FTS5
;; full-text search.  It uses the Org outline structure as natural
;; chunk boundaries — each heading and its body becomes a searchable
;; unit with inherited tags, properties, and org-id.
;;
;; Quick start:
;;
;;   (setq qorg-sources '(("notes" . "~/org/")))
;;   M-x qorg-index
;;   M-x qorg-search

;;; Code:

(require 'org)
(require 'org-element)
(require 'org-id)
(require 'json)

;;; User options

(defgroup qorg nil
  "Local search over Org files."
  :group 'org
  :prefix "qorg-")

(defcustom qorg-sources nil
  "Alist of (NAME . DIRECTORY) pairs to index.
Each entry defines a named collection of Org files."
  :type '(alist :key-type string :value-type directory))

(defcustom qorg-file-glob "*.org"
  "Glob pattern for Org files within sources."
  :type 'string)

(defcustom qorg-max-depth 3
  "Maximum heading depth to index as individual chunks.
Headings deeper than this are folded into their parent chunk."
  :type 'integer)

(defcustom qorg-db-path
  (expand-file-name "qorg/index.sqlite"
                    (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Path to the SQLite database."
  :type 'file)

(defcustom qorg-snippet-length 200
  "Maximum character length of search result snippets."
  :type 'integer)

;;; Database

(defvar qorg--db nil
  "Active SQLite database connection.")

(defun qorg--db ()
  "Return the database connection, opening it if needed."
  (unless (sqlitep qorg--db)
    (let ((dir (file-name-directory qorg-db-path)))
      (unless (file-directory-p dir)
        (make-directory dir t)))
    (setq qorg--db (sqlite-open qorg-db-path))
    (qorg--db-init qorg--db))
  qorg--db)

(defun qorg--db-init (db)
  "Initialize schema on DB."
  (sqlite-execute db "PRAGMA journal_mode=WAL")
  (sqlite-execute db "PRAGMA foreign_keys=ON")
  (sqlite-execute db "\
CREATE TABLE IF NOT EXISTS sources (
  name TEXT PRIMARY KEY,
  path TEXT NOT NULL,
  glob TEXT NOT NULL DEFAULT '*.org'
)")
  (sqlite-execute db "\
CREATE TABLE IF NOT EXISTS chunks (
  id TEXT PRIMARY KEY,
  source TEXT NOT NULL REFERENCES sources(name) ON DELETE CASCADE,
  file TEXT NOT NULL,
  heading_path TEXT NOT NULL,
  tags TEXT NOT NULL DEFAULT '',
  properties TEXT NOT NULL DEFAULT '{}',
  title TEXT NOT NULL,
  content TEXT NOT NULL,
  level INTEGER NOT NULL DEFAULT 0,
  pos INTEGER NOT NULL DEFAULT 1,
  hash TEXT NOT NULL,
  updated_at INTEGER NOT NULL
)")
  (sqlite-execute db "\
CREATE TABLE IF NOT EXISTS contexts (
  path_pattern TEXT PRIMARY KEY,
  description TEXT NOT NULL
)")
  ;; FTS5 virtual table
  (sqlite-execute db "\
CREATE VIRTUAL TABLE IF NOT EXISTS chunks_fts USING fts5 (
  title, content, tags, heading_path,
  content='chunks',
  content_rowid='rowid'
)")
  ;; Triggers to keep FTS in sync
  (sqlite-execute db "\
CREATE TRIGGER IF NOT EXISTS chunks_ai AFTER INSERT ON chunks BEGIN
  INSERT INTO chunks_fts (rowid, title, content, tags, heading_path)
  VALUES (new.rowid, new.title, new.content, new.tags, new.heading_path);
END")
  (sqlite-execute db "\
CREATE TRIGGER IF NOT EXISTS chunks_ad AFTER DELETE ON chunks BEGIN
  INSERT INTO chunks_fts (chunks_fts, rowid, title, content, tags, heading_path)
  VALUES ('delete', old.rowid, old.title, old.content, old.tags, old.heading_path);
END")
  (sqlite-execute db "\
CREATE TRIGGER IF NOT EXISTS chunks_au AFTER UPDATE ON chunks BEGIN
  INSERT INTO chunks_fts (chunks_fts, rowid, title, content, tags, heading_path)
  VALUES ('delete', old.rowid, old.title, old.content, old.tags, old.heading_path);
  INSERT INTO chunks_fts (rowid, title, content, tags, heading_path)
  VALUES (new.rowid, new.title, new.content, new.tags, new.heading_path);
END"))

(defun qorg-close-db ()
  "Close the database connection."
  (interactive)
  (when (sqlitep qorg--db)
    (sqlite-close qorg--db)
    (setq qorg--db nil)))

;;; Indexing

(defun qorg--collect-files (directory glob)
  "Return all Org files recursively under DIRECTORY.
GLOB is converted to a regexp for filtering (e.g. \"*.org\")."
  (let* ((regexp (wildcard-to-regexp glob)))
    (directory-files-recursively (expand-file-name directory) regexp)))

(defun qorg--heading-path (element)
  "Build the heading path string for ELEMENT up to the root."
  (let ((path nil)
        (el element))
    (while el
      (when (eq (org-element-type el) 'headline)
        (push (org-element-property :raw-value el) path))
      (setq el (org-element-property :parent el)))
    (string-join path " > ")))

(defun qorg--inherited-tags (element)
  "Collect all tags for ELEMENT including inherited ones."
  (let ((tags nil)
        (el element))
    (while el
      (when (eq (org-element-type el) 'headline)
        (let ((el-tags (org-element-property :tags el)))
          (when el-tags
            (setq tags (append el-tags tags)))))
      (setq el (org-element-property :parent el)))
    (delete-dups tags)))

(defun qorg--element-body (element)
  "Extract the body text of ELEMENT (without children headlines)."
  (let ((begin (org-element-property :contents-begin element))
        (end (org-element-property :contents-end element)))
    (when (and begin end)
      (let ((body-parts nil))
        (org-element-map (org-element-contents element)
            '(paragraph plain-list table src-block example-block
              quote-block verse-block drawer property-drawer
              fixed-width comment-block keyword)
          (lambda (child)
            (let ((cb (org-element-property :begin child))
                  (ce (org-element-property :end child)))
              (when (and cb ce)
                (push (string-trim
                       (buffer-substring-no-properties cb ce))
                      body-parts))))
          nil nil 'headline)
        (string-join (nreverse body-parts) "\n")))))

(defun qorg--properties-json (element)
  "Serialize the property drawer of ELEMENT as a JSON string."
  (let ((props nil))
    (org-element-map element 'node-property
      (lambda (np)
        (let ((key (org-element-property :key np))
              (val (org-element-property :value np)))
          (when (and key val
                     (not (member key '("ID" "CUSTOM_ID"))))
            (push (cons key val) props))))
      nil nil 'headline)
    (if props
        (json-encode props)
      "{}")))

(defun qorg--file-tags ()
  "Return filetags for the current Org buffer as a colon-separated string."
  (save-excursion
    (goto-char (point-min))
    (let ((tags nil))
      (while (re-search-forward "^#\\+FILETAGS:[ \t]+\\(.*\\)$" nil t)
        (let ((val (string-trim (match-string-no-properties 1))))
          (dolist (tag (split-string val ":" t "[ \t]+"))
            (push tag tags))))
      (when tags
        (mapconcat #'identity (nreverse tags) ":")))))

(defun qorg--file-level-chunk (file source _content-hash)
  "Create a chunk for file-level content (before first heading).
FILE is the path, SOURCE the collection name, _CONTENT-HASH unused."
  (let* ((begin (point-min))
         (first-hl (org-element-map (org-element-parse-buffer) 'headline
                     #'identity nil t))
         (end (if first-hl
                  (org-element-property :begin first-hl)
                (point-max)))
         (text (string-trim (buffer-substring-no-properties begin end))))
    (when (> (length text) 0)
      (let ((title (or (org-get-title)
                       (file-name-base file))))
        (list :id (or (org-id-get) (md5 (concat file ":preamble")))
              :source source
              :file file
              :heading-path title
              :tags (or (qorg--file-tags) "")
              :properties "{}"
              :title title
              :content text
              :level 0
              :pos 1
              :hash (md5 text))))))

(defun qorg--parse-file-chunks (file source)
  "Parse FILE and return a list of chunk plists for SOURCE."
  (let ((chunks nil)
        (file-abs (expand-file-name file)))
    (with-temp-buffer
      (insert-file-contents file-abs)
      (delay-mode-hooks (org-mode))
      ;; File-level preamble
      (let ((preamble (qorg--file-level-chunk file-abs source nil)))
        (when preamble
          (push preamble chunks)))
      ;; Headlines
      (let ((tree (org-element-parse-buffer)))
        (org-element-map tree 'headline
          (lambda (hl)
            (let ((level (org-element-property :level hl)))
              (when (<= level qorg-max-depth)
                (let* ((title (org-element-property :raw-value hl))
                       (body (qorg--element-body hl))
                       (full-text (if (and body (> (length body) 0))
                                      (concat title "\n" body)
                                    title))
                       (id (or (org-element-property :ID hl)
                               (md5 (concat file-abs ":"
                                            (number-to-string
                                             (org-element-property :begin hl)))))))
                  (push (list :id id
                              :source source
                              :file file-abs
                              :heading-path (qorg--heading-path hl)
                              :tags (mapconcat #'identity
                                               (qorg--inherited-tags hl) ":")
                              :properties (qorg--properties-json hl)
                              :title title
                              :content full-text
                              :level level
                              :pos (org-element-property :begin hl)
                              :hash (md5 full-text))
                        chunks))))))))
    (nreverse chunks)))

(defun qorg--store-chunk (db chunk)
  "Insert or update CHUNK in DB."
  (sqlite-execute db "\
INSERT INTO chunks (id, source, file, heading_path, tags, properties,
                    title, content, level, pos, hash, updated_at)
VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, unixepoch())
ON CONFLICT(id) DO UPDATE SET
  source=excluded.source, file=excluded.file,
  heading_path=excluded.heading_path, tags=excluded.tags,
  properties=excluded.properties, title=excluded.title,
  content=excluded.content, level=excluded.level,
  pos=excluded.pos, hash=excluded.hash, updated_at=excluded.updated_at
WHERE hash != excluded.hash"
                  (list (plist-get chunk :id)
                        (plist-get chunk :source)
                        (plist-get chunk :file)
                        (plist-get chunk :heading-path)
                        (plist-get chunk :tags)
                        (plist-get chunk :properties)
                        (plist-get chunk :title)
                        (plist-get chunk :content)
                        (plist-get chunk :level)
                        (plist-get chunk :pos)
                        (plist-get chunk :hash))))

(defun qorg--index-source (db name directory)
  "Index all Org files in DIRECTORY as source NAME into DB."
  (sqlite-execute db
                  "INSERT OR REPLACE INTO sources (name, path, glob) VALUES (?, ?, ?)"
                  (list name (expand-file-name directory) qorg-file-glob))
  (let* ((files (qorg--collect-files directory qorg-file-glob))
         (total (length files))
         (indexed 0))
    ;; Remove chunks for files that no longer exist
    (let ((stored-files (mapcar #'car
                                (sqlite-select db
                                               "SELECT DISTINCT file FROM chunks WHERE source = ?"
                                               (list name)))))
      (dolist (sf stored-files)
        (unless (file-exists-p sf)
          (sqlite-execute db "DELETE FROM chunks WHERE file = ? AND source = ?"
                          (list sf name)))))
    ;; Index each file
    (dolist (file files)
      (condition-case err
          (let ((chunks (qorg--parse-file-chunks file name)))
            (dolist (chunk chunks)
              (qorg--store-chunk db chunk))
            (cl-incf indexed))
        (error (message "qorg: error indexing %s: %s" file (error-message-string err)))))
    (cons indexed total)))

;;;###autoload
(defun qorg-index ()
  "Index all sources defined in `qorg-sources'."
  (interactive)
  (unless qorg-sources
    (user-error "No sources configured.  Set `qorg-sources' first"))
  (let ((db (qorg--db))
        (total-indexed 0)
        (total-files 0))
    (dolist (src qorg-sources)
      (let ((result (qorg--index-source db (car src) (cdr src))))
        (cl-incf total-indexed (car result))
        (cl-incf total-files (cdr result))))
    (message "qorg: indexed %d files (%d total)" total-indexed total-files)))

(defun qorg-index-file (&optional file)
  "Index a single FILE (defaults to current buffer's file).
Only works if the file belongs to a configured source."
  (interactive)
  (let* ((file (expand-file-name (or file (buffer-file-name))))
         (source (cl-find-if
                  (lambda (src)
                    (string-prefix-p (expand-file-name (cdr src)) file))
                  qorg-sources)))
    (if (not source)
        (when (called-interactively-p 'any)
          (message "qorg: %s not in any configured source" file))
      (let ((db (qorg--db))
            (chunks (qorg--parse-file-chunks file (car source))))
        ;; Remove old chunks for this file
        (sqlite-execute db "DELETE FROM chunks WHERE file = ?" (list file))
        (dolist (chunk chunks)
          (qorg--store-chunk db chunk))
        (when (called-interactively-p 'any)
          (message "qorg: indexed %d chunks from %s"
                   (length chunks) (file-name-nondirectory file)))))))

;;; Search

(defun qorg--fts-query (query &optional limit source)
  "Run FTS5 QUERY and return results.
LIMIT defaults to 20.  SOURCE restricts to a collection."
  (let* ((limit (or limit 20))
         (sql (concat
               "SELECT c.id, c.source, c.file, c.heading_path, c.title, c.tags,"
               "  c.level, c.pos,"
               "  snippet(chunks_fts, 1, '>>>', '<<<', '...', "
               (number-to-string (/ qorg-snippet-length 4)) "),"
               "  bm25(chunks_fts, 10.0, 5.0, 2.0, 3.0) as score"
               " FROM chunks_fts"
               " JOIN chunks c ON chunks_fts.rowid = c.rowid"
               " WHERE chunks_fts MATCH ?"
               (if source " AND c.source = ?" "")
               " ORDER BY score"
               " LIMIT ?"))
         (params (if source
                     (list query source limit)
                   (list query limit))))
    (sqlite-select (qorg--db) sql params)))

(defun qorg--format-score (bm25-score)
  "Convert BM25-SCORE (negative, lower=better) to a 0-100 display score."
  (let ((raw (abs bm25-score)))
    (min 100 (round (* (/ (min raw 30.0) 30.0) 100)))))

(defun qorg--context-for-source (source)
  "Return context descriptions relevant to SOURCE."
  (let ((rows (sqlite-select (qorg--db)
                             "SELECT path_pattern, description FROM contexts
                              WHERE ? LIKE path_pattern || '%'
                              ORDER BY length(path_pattern)"
                             (list source))))
    (mapconcat (lambda (row) (cadr row)) rows " | ")))

;;; Results buffer

(defvar qorg-results-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'qorg-visit)
    (define-key map (kbd "o") #'qorg-visit-other-window)
    (define-key map (kbd "n") #'qorg-results-next)
    (define-key map (kbd "p") #'qorg-results-prev)
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "g") #'qorg-results-revert)
    map))

(define-derived-mode qorg-results-mode special-mode "qorg-results"
  "Major mode for qorg search results."
  (setq-local revert-buffer-function #'qorg-results-revert)
  (setq truncate-lines t))

(defun qorg-results-next ()
  "Move to the next result."
  (interactive)
  (let ((pos (next-single-property-change (point) 'qorg-chunk-id)))
    (when pos
      (goto-char pos)
      (unless (get-text-property pos 'qorg-chunk-id)
        (let ((next (next-single-property-change pos 'qorg-chunk-id)))
          (when next (goto-char next)))))))

(defun qorg-results-prev ()
  "Move to the previous result."
  (interactive)
  (let ((pos (previous-single-property-change (point) 'qorg-chunk-id)))
    (when pos
      (goto-char pos)
      (unless (get-text-property pos 'qorg-chunk-id)
        (let ((prev (previous-single-property-change pos 'qorg-chunk-id)))
          (when prev (goto-char prev)))))))

(defun qorg--render-results (query results buf)
  "Render search RESULTS for QUERY into buffer BUF."
  (with-current-buffer buf
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (propertize (format "qorg search: %s\n" query) 'face 'bold))
      (insert (propertize (format "%d results\n\n" (length results))
                          'face 'shadow))
      (if (null results)
          (insert (propertize "No results found.\n" 'face 'italic))
        (dolist (row results)
          (let* ((id (nth 0 row))
                 (source (nth 1 row))
                 (file (nth 2 row))
                 (heading-path (nth 3 row))
                 (_title (nth 4 row))
                 (tags (nth 5 row))
                 (_level (nth 6 row))
                 (pos (nth 7 row))
                 (snippet (nth 8 row))
                 (score (qorg--format-score (nth 9 row)))
                 (context (qorg--context-for-source source))
                 (start (point)))
            (insert (propertize (format "%s" heading-path)
                                'face 'org-level-1))
            (insert (propertize (format "  %d%%" score)
                                'face (cond ((>= score 70) 'success)
                                            ((>= score 40) 'warning)
                                            (t 'shadow))))
            (insert "\n")
            (insert (propertize (format "%s" (abbreviate-file-name file))
                                'face 'link))
            (when (and tags (not (string-empty-p tags)))
              (insert (propertize (format "  :%s:" tags) 'face 'org-tag)))
            (insert "\n")
            (when (and context (not (string-empty-p context)))
              (insert (propertize (format "Context: %s\n" context) 'face 'italic)))
            ;; Snippet with highlight markers replaced
            (let ((snip (replace-regexp-in-string
                         ">>>" (propertize "" 'face nil)
                         (replace-regexp-in-string
                          "<<<" (propertize "" 'face nil)
                          snippet))))
              ;; Highlight the matches between >>> and <<<
              (setq snip (qorg--highlight-snippet snippet))
              (insert snip "\n"))
            (insert "\n")
            (put-text-property start (point) 'qorg-chunk-id id)
            (put-text-property start (point) 'qorg-file file)
            (put-text-property start (point) 'qorg-pos pos)))))
    (goto-char (point-min))
    (qorg-results-mode)
    (setq-local qorg--last-query query)))

(defun qorg--highlight-snippet (snippet)
  "Replace >>>...<<< markers in SNIPPET with highlighted text."
  (let ((result "")
        (start 0))
    (while (string-match ">>>\\(.*?\\)<<<" snippet start)
      (setq result (concat result
                           (substring snippet start (match-beginning 0))
                           (propertize (match-string 1 snippet)
                                       'face '(:inherit match))))
      (setq start (match-end 0)))
    (concat result (substring snippet start))))

;;;###autoload
(defun qorg-search (query)
  "Search indexed Org files for QUERY using BM25 full-text search."
  (interactive "sqorg search: ")
  (let* ((results (qorg--fts-query query))
         (buf (get-buffer-create "*qorg results*")))
    (qorg--render-results query results buf)
    (pop-to-buffer buf)))

;;;###autoload
(defun qorg-search-source (query source)
  "Search for QUERY within a specific SOURCE collection."
  (interactive
   (let* ((sources (mapcar #'car qorg-sources))
          (source (completing-read "Collection: " sources nil t))
          (query (read-string (format "qorg search [%s]: " source))))
     (list query source)))
  (let* ((results (qorg--fts-query query 20 source))
         (buf (get-buffer-create "*qorg results*")))
    (qorg--render-results query results buf)
    (pop-to-buffer buf)))

(defun qorg-results-revert (&optional _ignore-auto _noconfirm)
  "Re-run the last search."
  (interactive)
  (when (bound-and-true-p qorg--last-query)
    (let ((results (qorg--fts-query qorg--last-query)))
      (qorg--render-results qorg--last-query results (current-buffer)))))

;;; Navigation

;;;###autoload
(defun qorg-visit ()
  "Visit the Org heading at point in the results buffer."
  (interactive)
  (let ((file (get-text-property (point) 'qorg-file))
        (pos (get-text-property (point) 'qorg-pos))
        (id (get-text-property (point) 'qorg-chunk-id)))
    (unless file
      (user-error "No result at point"))
    (find-file file)
    ;; Try org-id first, fall back to position
    (let ((id-pos (org-id-find id 'marker)))
      (if id-pos
          (progn
            (switch-to-buffer (marker-buffer id-pos))
            (goto-char id-pos)
            (org-reveal)
            (org-fold-show-entry))
        (goto-char (max 1 pos))
        (org-reveal)
        (org-fold-show-entry)))))

(defun qorg-visit-other-window ()
  "Visit the Org heading at point in another window."
  (interactive)
  (let ((file (get-text-property (point) 'qorg-file))
        (pos (get-text-property (point) 'qorg-pos))
        (id (get-text-property (point) 'qorg-chunk-id)))
    (unless file
      (user-error "No result at point"))
    (find-file-other-window file)
    (let ((id-pos (org-id-find id 'marker)))
      (if id-pos
          (progn
            (switch-to-buffer-other-window (marker-buffer id-pos))
            (goto-char id-pos)
            (org-reveal)
            (org-fold-show-entry))
        (goto-char (max 1 pos))
        (org-reveal)
        (org-fold-show-entry)))))

;;; Context management

;;;###autoload
(defun qorg-context-add (path description)
  "Add context DESCRIPTION for PATH pattern."
  (interactive "sPath pattern: \nsDescription: ")
  (sqlite-execute (qorg--db)
                  "INSERT OR REPLACE INTO contexts (path_pattern, description) VALUES (?, ?)"
                  (list path description))
  (message "qorg: context added for %s" path))

;;;###autoload
(defun qorg-context-remove (path)
  "Remove context for PATH pattern."
  (interactive
   (let* ((rows (sqlite-select (qorg--db) "SELECT path_pattern FROM contexts"))
          (paths (mapcar #'car rows)))
     (list (completing-read "Remove context: " paths nil t))))
  (sqlite-execute (qorg--db) "DELETE FROM contexts WHERE path_pattern = ?"
                  (list path))
  (message "qorg: context removed for %s" path))

;;;###autoload
(defun qorg-context-list ()
  "List all configured contexts."
  (interactive)
  (let ((rows (sqlite-select (qorg--db)
                             "SELECT path_pattern, description FROM contexts
                              ORDER BY path_pattern")))
    (if (null rows)
        (message "qorg: no contexts configured")
      (with-current-buffer (get-buffer-create "*qorg contexts*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (propertize "qorg contexts\n\n" 'face 'bold))
          (dolist (row rows)
            (insert (propertize (car row) 'face 'font-lock-keyword-face))
            (insert "\n  " (cadr row) "\n\n")))
        (special-mode)
        (goto-char (point-min))
        (pop-to-buffer (current-buffer))))))

;;; Agent / programmatic interface

(defun qorg-search-json (query &optional limit source)
  "Search for QUERY and return results as a JSON string.
LIMIT defaults to 20.  SOURCE restricts to a collection."
  (let* ((results (qorg--fts-query query limit source))
         (items
          (mapcar
           (lambda (row)
             `((id . ,(nth 0 row))
               (source . ,(nth 1 row))
               (file . ,(nth 2 row))
               (heading_path . ,(nth 3 row))
               (title . ,(nth 4 row))
               (tags . ,(nth 5 row))
               (score . ,(qorg--format-score (nth 9 row)))
               (snippet . ,(nth 8 row))
               (context . ,(qorg--context-for-source (nth 1 row)))))
           results)))
    (json-encode items)))

(defun qorg-get (id-or-file)
  "Retrieve full content of a chunk by ID-OR-FILE."
  (let ((rows (sqlite-select
               (qorg--db)
               "SELECT id, source, file, heading_path, title, tags,
                       properties, content, level, pos
                FROM chunks WHERE id = ? OR file = ?
                LIMIT 1"
               (list id-or-file id-or-file))))
    (when rows
      (let ((row (car rows)))
        `((id . ,(nth 0 row))
          (source . ,(nth 1 row))
          (file . ,(nth 2 row))
          (heading_path . ,(nth 3 row))
          (title . ,(nth 4 row))
          (tags . ,(nth 5 row))
          (properties . ,(nth 6 row))
          (content . ,(nth 7 row))
          (level . ,(nth 8 row))
          (pos . ,(nth 9 row)))))))

;;; Status

;;;###autoload
(defun qorg-status ()
  "Show index status."
  (interactive)
  (let* ((db (qorg--db))
         (sources (sqlite-select db "SELECT name, path FROM sources"))
         (chunk-count (caar (sqlite-select db "SELECT COUNT(*) FROM chunks")))
         (file-count (caar (sqlite-select db "SELECT COUNT(DISTINCT file) FROM chunks"))))
    (message "qorg: %d chunks from %d files across %d sources"
             chunk-count file-count (length sources))
    (dolist (src sources)
      (let ((src-count (caar (sqlite-select
                              db "SELECT COUNT(*) FROM chunks WHERE source = ?"
                              (list (car src))))))
        (message "  %s: %s (%d chunks)"
                 (car src) (cadr src) src-count)))))

;;; Auto-index minor mode

(defun qorg--after-save-hook ()
  "Re-index current file if it belongs to a qorg source."
  (when (and (derived-mode-p 'org-mode)
             (buffer-file-name))
    (qorg-index-file)))

;;;###autoload
(define-minor-mode qorg-auto-index-mode
  "Automatically re-index Org files on save."
  :global t
  :lighter " qorg"
  (if qorg-auto-index-mode
      (add-hook 'after-save-hook #'qorg--after-save-hook)
    (remove-hook 'after-save-hook #'qorg--after-save-hook)))

;;; Completing read (for interactive search)

;;;###autoload
(defun qorg-find (query)
  "Search and jump to an Org heading using completion.
QUERY is the initial search term."
  (interactive "sqorg find: ")
  (let* ((results (qorg--fts-query query 50))
         (candidates
          (mapcar (lambda (row)
                    (cons (format "%s  [%s] %d%%"
                                  (nth 3 row)
                                  (nth 1 row)
                                  (qorg--format-score (nth 9 row)))
                          row))
                  results))
         (choice (completing-read "Jump to: " candidates nil t))
         (row (cdr (assoc choice candidates))))
    (when row
      (find-file (nth 2 row))
      (goto-char (max 1 (nth 7 row)))
      (org-reveal)
      (org-fold-show-entry))))

;;; CLI interface

(defun qorg--cli-load-config ()
  "Load user config for CLI usage.
Looks for ~/.config/qorg/config.el or ~/.qorg.el."
  (let ((xdg (expand-file-name "qorg/config.el"
                                (or (getenv "XDG_CONFIG_HOME") "~/.config")))
        (home (expand-file-name "~/.qorg.el")))
    (cond ((file-exists-p xdg) (load xdg nil t))
          ((file-exists-p home) (load home nil t)))))

(defun qorg--cli-search (args)
  "Handle CLI search command with ARGS."
  (let* ((format "json")
         (limit 20)
         (source nil)
         (query-parts nil))
    ;; Parse flags
    (while args
      (pcase (car args)
        ((or "-n" "--limit")
         (setq args (cdr args))
         (setq limit (string-to-number (car args))))
        ((or "-c" "--collection")
         (setq args (cdr args))
         (setq source (car args)))
        ((or "-f" "--format")
         (setq args (cdr args))
         (setq format (car args)))
        ("--full"
         (setq format "full"))
        (_
         (push (car args) query-parts)))
      (setq args (cdr args)))
    (let ((query (string-join (nreverse query-parts) " ")))
      (when (string-empty-p query)
        (princ "Usage: qorg search <query> [-n limit] [-c collection] [-f json|full]\n")
        (kill-emacs 1))
      (pcase format
        ("json"
         (princ (qorg-search-json query limit source))
         (princ "\n"))
        ("full"
         (let ((results (qorg--fts-query query limit source)))
           (dolist (row results)
             (let ((file (nth 2 row))
                   (heading-path (nth 3 row))
                   (tags (nth 5 row))
                   (score (qorg--format-score (nth 9 row)))
                   (context (qorg--context-for-source (nth 1 row))))
               (princ (format "--- %s  %d%%\n" heading-path score))
               (princ (format "File: %s\n" file))
               (when (and tags (not (string-empty-p tags)))
                 (princ (format "Tags: :%s:\n" tags)))
               (when (and context (not (string-empty-p context)))
                 (princ (format "Context: %s\n" context)))
               ;; Fetch full content
               (let ((content-row (sqlite-select
                                   (qorg--db)
                                   "SELECT content FROM chunks WHERE id = ?"
                                   (list (nth 0 row)))))
                 (when content-row
                   (princ "\n")
                   (princ (caar content-row))
                   (princ "\n")))
               (princ "\n")))))
        (_
         (princ (format "Unknown format: %s\n" format))
         (kill-emacs 1))))))

(defun qorg--cli-get (args)
  "Handle CLI get command with ARGS."
  (let ((id-or-file (car args)))
    (unless id-or-file
      (princ "Usage: qorg get <id-or-file>\n")
      (kill-emacs 1))
    (let ((result (qorg-get id-or-file)))
      (if result
          (progn
            (princ (json-encode result))
            (princ "\n"))
        (princ (format "Not found: %s\n" id-or-file))
        (kill-emacs 1)))))

(defun qorg--cli-status ()
  "Handle CLI status command."
  (let* ((db (qorg--db))
         (sources (sqlite-select db "SELECT name, path FROM sources"))
         (chunk-count (caar (sqlite-select db "SELECT COUNT(*) FROM chunks")))
         (file-count (caar (sqlite-select db "SELECT COUNT(DISTINCT file) FROM chunks")))
         (context-count (caar (sqlite-select db "SELECT COUNT(*) FROM contexts"))))
    (princ (format "%d chunks from %d files across %d sources\n"
                   chunk-count file-count (length sources)))
    (dolist (src sources)
      (let ((src-count (caar (sqlite-select
                              db "SELECT COUNT(*) FROM chunks WHERE source = ?"
                              (list (car src))))))
        (princ (format "  %s: %s (%d chunks)\n"
                       (car src) (cadr src) src-count))))
    (when (> context-count 0)
      (princ (format "\n%d contexts configured\n" context-count)))))

(defun qorg--cli-index ()
  "Handle CLI index command."
  (qorg-index))

(defun qorg--cli-context (args)
  "Handle CLI context subcommands with ARGS."
  (pcase (car args)
    ("add"
     (let ((path (nth 1 args))
           (desc (nth 2 args)))
       (unless (and path desc)
         (princ "Usage: qorg context add <path> <description>\n")
         (kill-emacs 1))
       (qorg-context-add path desc)))
    ("rm"
     (let ((path (nth 1 args)))
       (unless path
         (princ "Usage: qorg context rm <path>\n")
         (kill-emacs 1))
       (qorg-context-remove path)))
    ("list"
     (let ((rows (sqlite-select (qorg--db)
                                "SELECT path_pattern, description FROM contexts
                                 ORDER BY path_pattern")))
       (if (null rows)
           (princ "No contexts configured.\n")
         (dolist (row rows)
           (princ (format "%s\n  %s\n" (car row) (cadr row)))))))
    (_
     (princ "Usage: qorg context {add|rm|list}\n")
     (kill-emacs 1))))

(defun qorg-cli ()
  "Entry point for CLI usage."
  (qorg--cli-load-config)
  (let* ((args command-line-args-left)
         (cmd (car args))
         (rest (cdr args)))
    ;; Prevent Emacs from processing our args
    (setq command-line-args-left nil)
    (pcase cmd
      ("search"  (qorg--cli-search rest))
      ("get"     (qorg--cli-get rest))
      ("index"   (qorg--cli-index))
      ("status"  (qorg--cli-status))
      ("context" (qorg--cli-context rest))
      (_
       (princ "qorg - search your Org files\n\n")
       (princ "Commands:\n")
       (princ "  search <query>     BM25 full-text search (JSON output)\n")
       (princ "    -n <num>           Number of results (default: 20)\n")
       (princ "    -c <collection>    Restrict to a collection\n")
       (princ "    -f json|full       Output format (default: json)\n")
       (princ "    --full             Show full document content\n")
       (princ "  get <id>           Retrieve a chunk by ID\n")
       (princ "  index              Index all configured sources\n")
       (princ "  status             Show index statistics\n")
       (princ "  context add|rm|list  Manage context descriptions\n")
       (princ "\nConfig: ~/.config/qorg/config.el or ~/.qorg.el\n")
       (princ "  (setq qorg-sources '((\"notes\" . \"~/org/\")))\n")))
    (qorg-close-db)
    (kill-emacs 0)))

(provide 'qorg)
;;; qorg.el ends here
