;;; lispm-desktop-deepseek.el --- DeepSeek Harness on the desktop  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; DeepSeek Harness (`dsh') is one of the editor's agents, running over
;; ACP (`dsh --profile acp').  It behaves like the other agents: it takes
;; part while `dsh' is on PATH, starts from the agents' menus under
;; \\`C-c a d', shows its sessions in the agents sidebar, resumes them in
;; their working directory, renames, archives and deletes them.
;;
;; DeepSeek Harness differs from Claude Code and Codex in a few ways the
;; desktop bridges here, without touching LispM Agent:
;;
;; - its history is the projection cache under
;;   ~/.dsh/storages/session_projcache/sessions/, read without
;;   decompressing transcripts; subagent children are drawn under their
;;   parents through the parent's catalog;
;; - its transcripts are Zstandard-compressed JSONL, decompressed when
;;   opened as a transcript;
;; - its ACP server supports `session/resume' instead of `session/load';
;; - new sessions start at the ACP profile's model, which the profile's
;;   `cordis.patch.yml' overrides; LispM sets the configured default
;;   model and reasoning effort through `session/set_config_option' after
;;   `session/new' (and after `session/resume' when the session saved no
;;   effort);
;; - its ACP server only sends committed assistant messages and thoughts,
;;   not provider token deltas; thoughts arrive as `agent_thought_chunk'
;;   and are shown with a `✻ ' marker in `lispm-desktop-deepseek-thought';
;; - it has no ACP rename method, so titles renamed in Emacs are kept in
;;   `lispm-desktop-deepseek-titles-file';
;; - its ACP buffer is a read-only transcript; the desktop appends a typed
;;   prompt below it, where RET sends the draft with
;;   `lispm-agents-acp-deliver'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)
(require 'lispm-acp)
(require 'lispm-agents)
(require 'lispm-agents-acp)
(require 'lispm-agents-sessions)
(require 'lispm-desktop-core)

(defconst lispm-desktop-deepseek-agent 'deepseek-harness
  "The agent key of DeepSeek Harness.")

(defcustom lispm-desktop-deepseek-home nil
  "DeepSeek Harness's home directory, or nil for the default.
The default is the DSH_HOME environment variable, else \"~/.dsh\"."
  :type '(choice (const :tag "Default" nil) directory)
  :group 'lispm-desktop)

(defcustom lispm-desktop-deepseek-default-model nil
  "Model to select in new DeepSeek Harness sessions, as (PROVIDER MODEL).
When nil, the model is read from the `agent-default-model' entry of
~/.dsh/profiles/acp/cordis.patch.yml.  When neither names one, the ACP
profile's own default is left as it is."
  :type '(choice (const :tag "From the dsh profile" nil)
                 (repeat string))
  :group 'lispm-desktop)

(defcustom lispm-desktop-deepseek-reasoning-effort "high"
  "Reasoning effort to select in new DeepSeek Harness sessions.
When non-nil, it is selected after the default model when that
model's ACP session offers the level in its `reasoning_effort'
option.  When nil, or when the offered model does not support the
level, the model's own default is left as it is."
  :type '(choice (const :tag "Model default" nil)
                 (const "low")
                 (const "high")
                 (const "max")
                 (string :tag "Other level"))
  :group 'lispm-desktop)

(defface lispm-desktop-deepseek-thought
  '((t :inherit shadow :slant italic))
  "Face of DeepSeek Harness's reasoning in its ACP transcript."
  :group 'lispm-desktop)

(defcustom lispm-desktop-deepseek-titles-file nil
  "File keeping titles renamed for DeepSeek Harness sessions.
When nil, use \"lispm-desktop-deepseek-titles.eld\" in the user's Emacs
directory."
  :type '(choice (const :tag "Default" nil) file)
  :group 'lispm-desktop)

(defcustom lispm-desktop-deepseek-transcript-cache-directory nil
  "Directory holding decompressed DeepSeek Harness transcripts.
When nil, use \"lispm-desktop/deepseek-transcripts/\" in the user's Emacs
directory."
  :type '(choice (const :tag "Default" nil) directory)
  :group 'lispm-desktop)

(defconst lispm-desktop-deepseek--separator-codes '(?/ ?\\ ?:)
  "Characters separating path components in a DeepSeek project path.")

(defun lispm-desktop-deepseek--home ()
  "Return DeepSeek Harness's home directory, with a trailing slash.
`lispm-desktop-deepseek-home' wins, then DSH_HOME.  An empty or
whitespace-only value counts as unset, as it does for DeepSeek Harness,
which then uses \"~/.dsh\"."
  (let* ((configured (and (stringp lispm-desktop-deepseek-home)
                          (not (string-blank-p lispm-desktop-deepseek-home))
                          lispm-desktop-deepseek-home))
         (env (getenv "DSH_HOME"))
         (selected (or configured
                       (and (stringp env) (not (string-blank-p env)) env)
                       "~/.dsh"))
         (path (if (string-prefix-p "~\\" selected)
                   (expand-file-name (concat "~/" (substring selected 2)))
                 (expand-file-name selected))))
    (file-name-as-directory path)))

(defun lispm-desktop-deepseek--projcache-directory ()
  "Return the directory of DeepSeek Harness's projection cache."
  (expand-file-name "storages/session_projcache/sessions/"
                    (lispm-desktop-deepseek--home)))

(defun lispm-desktop-deepseek--sessions-directory ()
  "Return the root directory of DeepSeek Harness's transcripts."
  (expand-file-name "sessions/" (lispm-desktop-deepseek--home)))

(defun lispm-desktop-deepseek--projcache-file (id)
  "Return the projection cache file of DeepSeek session ID."
  (expand-file-name (concat id ".json")
                    (lispm-desktop-deepseek--projcache-directory)))

(defun lispm-desktop-deepseek--profile-patch-file ()
  "Return the ACP profile's patch file."
  (expand-file-name "profiles/acp/cordis.patch.yml"
                    (lispm-desktop-deepseek--home)))

(defun lispm-desktop-deepseek-titles-file ()
  "Return the file holding renamed DeepSeek session titles."
  (or lispm-desktop-deepseek-titles-file
      (locate-user-emacs-file "lispm-desktop-deepseek-titles.eld")))

(defun lispm-desktop-deepseek-transcript-cache-directory ()
  "Return the directory holding decompressed DeepSeek transcripts."
  (let ((dir (or lispm-desktop-deepseek-transcript-cache-directory
                 (locate-user-emacs-file "lispm-desktop/deepseek-transcripts/"))))
    (file-name-as-directory (expand-file-name dir))))

;;;; Path encoding, as DeepSeek Harness writes its directories

(defun lispm-desktop-deepseek--utf16-units (string)
  "Return STRING's JavaScript UTF-16 code units as a list of integers."
  (let (units)
    (mapc (lambda (ch)
            (let ((code (if (characterp ch) ch ?\uFFFD)))
              (if (<= code #xFFFF)
                  (push code units)
                (let* ((value (- code #x10000))
                       (high (+ #xD800 (ash value -10)))
                       (low (+ #xDC00 (logand value #x3FF))))
                  (push high units)
                  (push low units)))))
          string)
    (nreverse units)))

(defun lispm-desktop-deepseek--escape-unit (code)
  "Return DeepSeek's path escape of UTF-16 code unit CODE."
  (format "~%04X" code))

(defun lispm-desktop-deepseek--safe-unit-p (code)
  "Return non-nil when CODE is a literal path character in DeepSeek."
  (and (not (= code ?~))
       (or (and (>= code ?0) (<= code ?9))
           (and (>= code ?A) (<= code ?Z))
           (and (>= code ?a) (<= code ?z))
           (memq code '(?. ?_ ?-)))))

(defun lispm-desktop-deepseek--project-key (cwd)
  "Return DeepSeek Harness's project directory key for CWD.
This matches `projectKey' of its session persistence: path separators
become single dashes, unsafe characters become `~XXXX', the result is
bounded to 251 characters and wrapped in double dashes."
  (unless (and (stringp cwd) (> (length cwd) 0))
    (error "Cannot encode an empty project path"))
  (let ((readable "")
        (separator-run nil))
    (dolist (code (lispm-desktop-deepseek--utf16-units cwd))
      (cond
       ((memq code lispm-desktop-deepseek--separator-codes)
        (unless separator-run (setq readable (concat readable "-")))
        (setq separator-run t))
       ((lispm-desktop-deepseek--safe-unit-p code)
        (setq readable (concat readable (char-to-string code))
              separator-run nil))
       (t
        (setq readable (concat readable
                               (lispm-desktop-deepseek--escape-unit code))
              separator-run nil))))
    (let ((slug (replace-regexp-in-string "\\`-+" "" readable)))
      (when (string-empty-p slug) (setq slug "root"))
      (format "--%s--" (substring slug 0 (min 251 (length slug)))))))

(defun lispm-desktop-deepseek--encode-segment (raw)
  "Return RAW encoded as one safe path segment as DeepSeek does."
  (unless (and (stringp raw) (> (length raw) 0))
    (error "Cannot encode an empty path segment"))
  (cond
   ((equal raw ".") "~002E")
   ((equal raw "..") "~002E~002E")
   (t
    (let ((out ""))
      (dolist (code (lispm-desktop-deepseek--utf16-units raw))
        (setq out (concat out
                          (if (lispm-desktop-deepseek--safe-unit-p code)
                              (char-to-string code)
                            (lispm-desktop-deepseek--escape-unit code)))))
      out))))

(defun lispm-desktop-deepseek--session-directory (id cwd)
  "Return the session directory of DeepSeek session ID in CWD."
  (expand-file-name (lispm-desktop-deepseek--encode-segment id)
                    (expand-file-name (lispm-desktop-deepseek--project-key cwd)
                                      (lispm-desktop-deepseek--sessions-directory))))

(defun lispm-desktop-deepseek--transcript-file (id cwd)
  "Return ID's transcript file in CWD when it exists, else nil."
  (when (and (stringp id) (stringp cwd) (> (length id) 0))
    (let* ((dir (lispm-desktop-deepseek--session-directory id cwd))
           (candidates
            (when (file-directory-p dir)
              (seq-filter
               (lambda (file)
                 (and (file-regular-p file)
                      (string-match-p "\\`session\\.v[0-9]+\\.jsonl\\(?:\\.zstd?\\)?\\'"
                                      (file-name-nondirectory file))))
               (directory-files dir t)))))
      (car (sort candidates
                 (lambda (a b)
                   (let* ((na (file-name-nondirectory a))
                          (nb (file-name-nondirectory b))
                          (va (if (string-match "v\\([0-9]+\\)" na)
                                  (string-to-number (match-string 1 na)) 0))
                          (vb (if (string-match "v\\([0-9]+\\)" nb)
                                  (string-to-number (match-string 1 nb)) 0)))
                     (if (= va vb)
                         (string> na nb)
                       (> va vb)))))))))

;;;; Titles renamed in Emacs

(defun lispm-desktop-deepseek--read-titles ()
  "Return the alist of titles renamed for DeepSeek sessions."
  (let ((file (lispm-desktop-deepseek-titles-file)))
    (when (file-exists-p file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (let ((data (read (current-buffer))))
              (when (and (listp data)
                         (cl-every (lambda (entry)
                                     (and (consp entry)
                                          (stringp (car entry))
                                          (stringp (cdr entry))))
                                   data))
                data)))
        (error nil)))))

(defun lispm-desktop-deepseek--write-titles (titles)
  "Write the alist TITLES of renamed DeepSeek sessions."
  (let* ((file (lispm-desktop-deepseek-titles-file))
         (part (concat file ".part")))
    (make-directory (file-name-directory file) t)
    (let ((coding-system-for-write 'utf-8-unix))
      (with-temp-buffer
        (let ((print-length nil)
              (print-level nil))
          (prin1 (sort (copy-sequence titles)
                       (lambda (a b) (string< (car a) (car b))))
                 (current-buffer))
          (insert "\n"))
        (write-region (point-min) (point-max) part nil 'silent)))
    (rename-file part file t)))

(defun lispm-desktop-deepseek--rename (session title)
  "Rename DeepSeek SESSION to TITLE and return TITLE.
DeepSeek Harness has no ACP rename method, so the desktop keeps titles
renamed here in `lispm-desktop-deepseek-titles-file'."
  (let* ((id (plist-get session :id))
         (title (string-trim (or title ""))))
    (unless (and (stringp id) (> (length id) 0))
      (user-error (lispm-desktop-tr "Session has no id")))
    (when (string-empty-p title)
      (user-error (lispm-desktop-tr "Title must not be empty")))
    (let* ((titles (lispm-desktop-deepseek--read-titles))
           (others (cl-remove id titles :key #'car :test #'equal)))
      (lispm-desktop-deepseek--write-titles (cons (cons id title) others)))
    (when (hash-table-p lispm-agents-acp--records)
      (when-let* ((record (gethash (cons lispm-desktop-deepseek-agent id)
                                   lispm-agents-acp--records)))
        (puthash (cons lispm-desktop-deepseek-agent id)
                 (plist-put (copy-sequence record) :title title)
                 lispm-agents-acp--records)))
    (dolist (buffer (buffer-list))
      (when (and (buffer-live-p buffer)
                 (eq (buffer-local-value 'lispm-agents-buffer-agent buffer)
                     lispm-desktop-deepseek-agent)
                 (equal (buffer-local-value 'lispm-agents-buffer-session-id buffer)
                        id))
        (with-current-buffer buffer
          (setq lispm-agents-buffer-title title))))
    title))

;;;; Reading DeepSeek Harness's sessions

(defun lispm-desktop-deepseek--read-json-file (file)
  "Read the JSON document in FILE as a plist."
  (with-temp-buffer
    (insert-file-contents file)
    (json-parse-buffer :object-type 'plist
                       :array-type 'list
                       :null-object nil
                       :false-object :false)))

(defun lispm-desktop-deepseek--row-val (rows key)
  "Return the value of projection ROWS at KEY, a keyword symbol."
  (let ((row (and (listp rows) (plist-get rows key))))
    (and (listp row) (plist-get row :val))))

(defun lispm-desktop-deepseek--file-time (file)
  "Return FILE's modification time as float seconds, or nil."
  (when (and (stringp file) (file-exists-p file))
    (float-time (file-attribute-modification-time (file-attributes file)))))

(defun lispm-desktop-deepseek--session-time (projcache transcript)
  "Return the freshness time of a session from PROJCACHE and TRANSCRIPT."
  (let ((times (delq nil (list (lispm-desktop-deepseek--file-time projcache)
                               (lispm-desktop-deepseek--file-time transcript)))))
    (if times (apply #'max times) 0.0)))

(defun lispm-desktop-deepseek--catalog-entries (rows)
  "Return subagent catalog entries in projection ROWS, oldest chunks first."
  (let* ((catalog (lispm-desktop-deepseek--row-val rows :subagentCatalog))
         (head (and (listp catalog) (plist-get catalog :head)))
         (chunks nil)
         (result nil))
    (while (and (listp head) (not (memq head chunks)))
      (push head chunks)
      (setq head (plist-get head :previous)))
    ;; CHUNKS ends oldest first, the order DeepSeek iterates them in.
    (dolist (chunk chunks)
      (dolist (entry (plist-get chunk :values))
        (push entry result)))
    (nreverse result)))

(defun lispm-desktop-deepseek--subagent-label (rows)
  "Return the label of a subagent session from its projection ROWS."
  (let* ((subagent (lispm-desktop-deepseek--row-val rows :subagent))
         (identity (and (listp subagent) (plist-get subagent :identity)))
         (label (and (listp identity) (plist-get identity :label))))
    (and (stringp label) (not (string-blank-p label)) (string-trim label))))

(defun lispm-desktop-deepseek--first-prompt (rows)
  "Return the first prompt text of projection ROWS, or nil."
  (let* ((input (lispm-desktop-deepseek--row-val rows :titleInput))
         (first (and (listp input) (plist-get input :first)))
         (text (and (listp first) (plist-get first :text))))
    (and (stringp text) (not (string-blank-p text)) text)))

(defun lispm-desktop-deepseek--title-from (rows subagent-label overrides id)
  "Return the title of a session from ROWS and SUBAGENT-LABEL.
OVERRIDES is the alist of renamed titles and ID the session's id."
  (or (cdr (assoc id overrides))
      subagent-label
      (let ((title (lispm-desktop-deepseek--row-val rows :title)))
        (when (and (stringp title) (not (string-blank-p title)))
          (string-trim title)))
      (let ((first (lispm-desktop-deepseek--first-prompt rows)))
        (when first
          (let ((title (lispm-agents-one-line first lispm-agents-title-width)))
            (unless (string-empty-p title) title))))))

(defun lispm-desktop-deepseek--is-subagent-p (rows)
  "Return non-nil when projection ROWS describe a subagent session."
  (and (lispm-desktop-deepseek--row-val rows :subagent) t))

(defun lispm-desktop-deepseek--record-session (record override)
  "Return a session plist for live ACP RECORD, using OVERRIDE as its title."
  (let* ((id (plist-get record :id))
         (cwd (or (plist-get record :cwd) default-directory))
         (title (or override (plist-get record :title))))
    (when (and (stringp id) (> (length id) 0) (stringp cwd))
      (let ((transcript (lispm-desktop-deepseek--transcript-file id cwd)))
        (list :agent lispm-desktop-deepseek-agent
              :id id
              :cwd cwd
              :title (and (stringp title) (not (string-blank-p title))
                          (string-trim title))
              :started (or (plist-get record :started) (float-time))
              :time (max (or (plist-get record :time) 0.0)
                         (or (lispm-desktop-deepseek--file-time transcript) 0.0))
              :file transcript
              :deepseek-live t)))))

(defun lispm-desktop-deepseek--merge-live (sessions records overrides)
  "Merge live RECORDS into SESSIONS, an id-to-session hash table.
OVERRIDES is the alist of renamed titles.  Return the resulting hash table."
  (when (hash-table-p records)
    (maphash
     (lambda (key record)
       (when (and (consp key)
                  (eq (car key) lispm-desktop-deepseek-agent)
                  (listp record))
         (let* ((id (plist-get record :id))
                (override (cdr (assoc id overrides)))
                (live (lispm-desktop-deepseek--record-session record override))
                (existing (and live (gethash id sessions))))
           (when live
             (if existing
                 (let ((merged (copy-sequence existing)))
                   (setq merged (plist-put merged :deepseek-live t))
                   (when (and (null (plist-get merged :title)) override)
                     (setq merged (plist-put merged :title override)))
                   (when (null (plist-get merged :title))
                     (setq merged (plist-put merged :title (plist-get live :title))))
                   (when (null (plist-get merged :started))
                     (setq merged (plist-put merged :started (plist-get live :started))))
                   (when (null (plist-get merged :file))
                     (setq merged (plist-put merged :file (plist-get live :file))))
                   (setq merged (plist-put merged :time
                                           (max (or (plist-get merged :time) 0.0)
                                                (or (plist-get live :time) 0.0))))
                   (puthash id merged sessions))
               (puthash id live sessions))))))
     records))
  sessions)

(defun lispm-desktop-deepseek--visible-p (session)
  "Return non-nil when SESSION should appear in the session list."
  (or (plist-get session :deepseek-live)
      (plist-get session :deepseek-subagent)
      (plist-get session :title)))

(defun lispm-desktop-deepseek--sessions ()
  "Return DeepSeek Harness sessions, as `lispm-agents-define' expects."
  (let* ((overrides (lispm-desktop-deepseek--read-titles))
         (files (let ((dir (lispm-desktop-deepseek--projcache-directory)))
                  (when (file-directory-p dir)
                    (seq-filter #'file-regular-p
                                (directory-files dir t "\\`[^/]+\\.json\\'")))))
         (raw nil)
         (parents (make-hash-table :test #'equal))
         (catalog-labels (make-hash-table :test #'equal))
         (sessions (make-hash-table :test #'equal)))
    (dolist (file files)
      (let ((id (file-name-base file)))
        (condition-case nil
            (let* ((doc (lispm-desktop-deepseek--read-json-file file))
                   (record (plist-get doc :record))
                   (rows (and (listp record) (plist-get record :rows))))
              (when (and (stringp id) (listp rows))
                (push (list id file rows record) raw)
                (dolist (entry (lispm-desktop-deepseek--catalog-entries rows))
                  (let ((child (and (listp entry) (plist-get entry :childId)))
                        (label (and (listp entry) (plist-get entry :label))))
                    (when (stringp child)
                      (puthash child id parents)
                      (when (and (stringp label) (not (string-blank-p label)))
                        (puthash child (string-trim label) catalog-labels)))))))
          (error nil))))
    (dolist (entry raw)
      (pcase-let* ((`(,id ,file ,rows ,record) entry)
                   (identity (and (listp record) (plist-get record :identity)))
                   (cwd (or (and (listp identity) (plist-get identity :cwd))
                            (let ((working (lispm-desktop-deepseek--row-val
                                            rows :workingDirectory)))
                              (and (stringp working) working))))
                   (subagent (lispm-desktop-deepseek--is-subagent-p rows))
                   (label (or (lispm-desktop-deepseek--subagent-label rows)
                              (gethash id catalog-labels)))
                   (title (lispm-desktop-deepseek--title-from
                           rows label overrides id))
                   (first (lispm-desktop-deepseek--first-prompt rows))
                   (created (and (listp identity) (plist-get identity :createdAt)))
                   (started (and (numberp created) (/ (float created) 1000.0)))
                   (parent (gethash id parents))
                   (transcript (and (stringp cwd)
                                    (lispm-desktop-deepseek--transcript-file id cwd))))
        (when (stringp cwd)
          (puthash id
                   (list :agent lispm-desktop-deepseek-agent
                         :id id
                         :cwd cwd
                         :title title
                         :started started
                         :time (lispm-desktop-deepseek--session-time file transcript)
                         :file transcript
                         :parent (and (stringp parent) (not (equal parent id))
                                      parent)
                         :deepseek-subagent subagent
                         :deepseek-first first)
                   sessions))))
    (lispm-desktop-deepseek--merge-live sessions
                                        lispm-agents-acp--records
                                        overrides)
    (let (result)
      (maphash (lambda (_id session)
                 (when (lispm-desktop-deepseek--visible-p session)
                   (push session result)))
               sessions)
      (sort result
            (lambda (a b)
              (> (or (plist-get a :time) 0.0)
                 (or (plist-get b :time) 0.0)))))))

(defun lispm-desktop-deepseek--session-files (session)
  "Return the files and directories recording DeepSeek SESSION."
  (let* ((id (plist-get session :id))
         (cwd (plist-get session :cwd))
         (projcache (and (stringp id) (lispm-desktop-deepseek--projcache-file id)))
         (dir (and (stringp id) (stringp cwd)
                   (lispm-desktop-deepseek--session-directory id cwd)))
         (transcript (plist-get session :file)))
    (cond
     ((and dir (file-directory-p dir))
      (delq nil (list (and projcache (file-exists-p projcache) projcache)
                      dir)))
     (t
      (delq nil (list (and projcache (file-exists-p projcache) projcache)
                      (and (stringp transcript) (file-exists-p transcript)
                           transcript)))))))

(defun lispm-desktop-deepseek--resumable-p (session)
  "Return non-nil when DeepSeek SESSION can be resumed.
A subagent's session is opened as its transcript instead; DeepSeek runs
subagents for the session that started them."
  (not (plist-get session :deepseek-subagent)))

(defun lispm-desktop-deepseek--short-id (id)
  "Return the short form of DeepSeek session ID."
  (let* ((string (or id ""))
         (bare (if (string-prefix-p "session-" string)
                   (substring string (length "session-"))
                 string)))
    (if (string-empty-p bare)
        string
      (substring bare 0 (min 8 (length bare))))))

(defun lispm-desktop-deepseek--transcript (session)
  "Return a plaintext file of DeepSeek SESSION's transcript.
A Zstandard-compressed transcript is decompressed into
`lispm-desktop-deepseek-transcript-cache-directory' and reused while
newer than its source; without `zstd' the source file is returned."
  (let ((file (plist-get session :file)))
    (when (and (stringp file) (file-exists-p file))
      (if (not (string-match-p "\\.zstd?\\'" file))
          file
        (let* ((cache-dir (lispm-desktop-deepseek-transcript-cache-directory))
               (base (file-name-nondirectory file))
               (plain-name (replace-regexp-in-string "\\.zstd?\\'" "" base))
               (cache (expand-file-name plain-name
                                        (expand-file-name (md5 file) cache-dir)))
               (source-time (lispm-desktop-deepseek--file-time file))
               (cache-time (lispm-desktop-deepseek--file-time cache))
               (zstd (executable-find "zstd")))
          (cond
           ((and cache-time source-time (>= cache-time source-time))
            cache)
           ((null zstd)
            file)
           (t
            (make-directory (file-name-directory cache) t)
            (let ((part (format "%s.part-%d" cache (emacs-pid))))
              (condition-case nil
                  (let ((status (call-process zstd nil (list :file part)
                                              nil "-dc" file)))
                    (if (and (eql status 0) (file-exists-p part))
                        (progn
                          (rename-file part cache t)
                          cache)
                      (ignore-errors (delete-file part))
                      file))
                (error
                 (ignore-errors (delete-file part))
                 file))))))))))

;;;; Default model

(defun lispm-desktop-deepseek--yaml-scalar (text)
  "Return the scalar value of the YAML line value TEXT."
  (let ((string (string-trim text)))
    (cond
     ((string-prefix-p "\"" string)
      (let ((i 1)
            (n (length string))
            (done nil)
            (out nil))
        (while (and (< i n) (not done))
          (let ((ch (aref string i)))
            (cond
             ((eq ch ?\")
              (setq done t
                    i (1+ i)))
             ((eq ch ?\\)
              (setq i (1+ i))
              (when (< i n)
                (let ((esc (aref string i)))
                  (push (pcase esc
                          (?n ?\n)
                          (?t ?\t)
                          (?r ?\r)
                          (?0 ?\0)
                          (?b ?\b)
                          (?f ?\f)
                          (?\" ?\")
                          (?\\ ?\\)
                          (?/ ?/)
                          (_ esc))
                        out))
                  (setq i (1+ i))))
             (t
              (push ch out)
              (setq i (1+ i))))))
        (when done
          (apply #'string (nreverse out)))))
     ((string-prefix-p "'" string)
      (let ((i 1)
            (n (length string))
            (done nil)
            (out nil))
        (while (and (< i n) (not done))
          (let ((ch (aref string i)))
            (if (eq ch ?')
                (if (and (< (1+ i) n) (eq (aref string (1+ i)) ?'))
                    (progn
                      (push ?' out)
                      (setq i (+ i 2)))
                  (setq done t
                        i (1+ i)))
              (push ch out)
              (setq i (1+ i)))))
        (when done
          (apply #'string (nreverse out)))))
     (t
      (let ((value (replace-regexp-in-string "[ \t]+#.*\\'" "" string)))
        (setq value (string-trim value))
        (unless (string-empty-p value) value))))))

(defun lispm-desktop-deepseek--parse-default-model (text)
  "Return the `agent-default-model' provider and model in profile TEXT."
  (let ((lines (split-string (or text "") "\n"))
        (inside nil)
        (entry-indent 0)
        (config nil)
        (config-indent 0)
        (child-indent nil)
        (provider nil)
        (model nil))
    (dolist (line lines)
      (let ((indent (or (string-match "[^ \t]" line) (length line))))
        (cond
         ((string-match "\\`[ \t]*-[ \t]+id:[ \t]+agent-default-model\\(?:[ \t]+#.*\\)?[ \t]*\\'" line)
          (setq inside t
                entry-indent indent
                config nil
                config-indent 0
                child-indent nil
                provider nil
                model nil))
         ((not inside) nil)
         ((string-match "\\`[ \t]*\\(?:#.*\\)?\\'" line) nil)
         ((<= indent entry-indent)
          (setq inside nil config nil))
         ((not config)
          (when (string-match "\\`[ \t]*config:[ \t]*\\(?:#.*\\)?\\'" line)
            (setq config t
                  config-indent indent
                  child-indent nil)))
         ((<= indent config-indent)
          (setq config nil))
         (t
          (when (or (null child-indent) (< indent child-indent))
            (setq child-indent indent))
          (when (and (= indent child-indent)
                     (string-match "\\`[ \t]+\\(provider\\|model\\):[ \t]*\\(.*\\)\\'" line))
            (let* ((key (match-string 1 line))
                   (value (lispm-desktop-deepseek--yaml-scalar (match-string 2 line))))
              (pcase key
                ("provider" (setq provider value))
                ("model" (setq model value)))))))))
    (when (and provider model)
      (list provider model))))

(defun lispm-desktop-deepseek--profile-default-model ()
  "Return the default model configured in the ACP profile, or nil."
  (let ((file (lispm-desktop-deepseek--profile-patch-file)))
    (when (file-exists-p file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (lispm-desktop-deepseek--parse-default-model (buffer-string)))
        (error nil)))))

(defun lispm-desktop-deepseek--default-model ()
  "Return the default model to select, as (PROVIDER MODEL), or nil."
  (let ((configured lispm-desktop-deepseek-default-model))
    (cond
     ((and (listp configured)
           (= (length configured) 2)
           (cl-every #'stringp configured)
           (not (string-blank-p (nth 0 configured)))
           (not (string-blank-p (nth 1 configured))))
      (list (string-trim (nth 0 configured)) (string-trim (nth 1 configured))))
     ((null configured)
      (lispm-desktop-deepseek--profile-default-model))
     (t nil))))

;;;; ACP session model configuration

(defun lispm-desktop-deepseek--client-p (client)
  "Return non-nil when CLIENT runs DeepSeek Harness's ACP server."
  (let ((program (and (lispm-acp-client-p client)
                      (lispm-acp-client-program client)))
        (info (and (lispm-acp-client-p client)
                   (lispm-acp-client-agent-info client))))
    (or (and (stringp program)
             (equal (file-name-nondirectory program) "dsh"))
        (and (listp info)
             (stringp (plist-get info :name))
             (string-prefix-p "deepseek-harness" (plist-get info :name))))))

(defun lispm-desktop-deepseek--supports-load-p (client)
  "Return non-nil when CLIENT's ACP server advertises `session/load'."
  (let ((capabilities (and (lispm-acp-client-p client)
                           (lispm-acp-client-agent-capabilities client))))
    (and (listp capabilities)
         (eq (plist-get capabilities :loadSession) t))))

(defun lispm-desktop-deepseek--supports-resume-p (client)
  "Return non-nil when CLIENT's ACP server advertises `session/resume'.
An empty JSON object parses to nil, so the key itself is checked;
an explicit false value means the server does not support it."
  (let* ((capabilities (and (lispm-acp-client-p client)
                            (lispm-acp-client-agent-capabilities client)))
         (sessions (and (listp capabilities)
                        (plist-get capabilities :sessionCapabilities))))
    (and (consp sessions)
         (plist-member sessions :resume)
         (not (eq (plist-get sessions :resume) :false))
         t)))

(defun lispm-desktop-deepseek--value-matches-p (value provider model)
  "Return non-nil when opaque VALUE selects PROVIDER and MODEL."
  (condition-case nil
      (let ((parsed (json-parse-string value
                                       :object-type 'plist
                                       :array-type 'list
                                       :null-object nil
                                       :false-object :false)))
        (and (listp parsed)
             (= (length parsed) 2)
             (stringp (nth 0 parsed))
             (stringp (nth 1 parsed))
             (equal (nth 0 parsed) provider)
             (equal (nth 1 parsed) model)))
    (error nil)))

(defun lispm-desktop-deepseek--model-option (config-options)
  "Return the model select option in CONFIG-OPTIONS, or nil."
  (seq-find (lambda (option)
              (and (listp option)
                   (equal (plist-get option :id) "model")
                   (equal (plist-get option :type) "select")))
            config-options))

(defun lispm-desktop-deepseek--select-option-value (option provider model)
  "Return the exact opaque value in OPTION selecting PROVIDER and MODEL."
  (let ((values nil)
        (canonical (decode-coding-string
                    (json-serialize (vector provider model)) 'utf-8))
        found)
    (cl-labels
        ((visit (entries)
           (when (listp entries)
             (dolist (entry entries)
               (when (and (not found) (listp entry))
                 (cond
                  ((stringp (plist-get entry :value))
                   (push (plist-get entry :value) values))
                  ((listp (plist-get entry :options))
                   (visit (plist-get entry :options)))))))))
      (visit (plist-get option :options))
      ;; DeepSeek Harness compares the value by its exact JSON text, so
      ;; prefer the canonical spelling before a differently spaced match.
      (setq found (or (seq-find (lambda (value) (equal value canonical)) values)
                      (seq-find (lambda (value)
                                  (lispm-desktop-deepseek--value-matches-p
                                   value provider model))
                                values))))
    found))

(defun lispm-desktop-deepseek--reasoning-option (config-options)
  "Return the reasoning effort select option in CONFIG-OPTIONS, or nil."
  (and (listp config-options)
       (seq-find (lambda (option)
                   (and (listp option)
                        (equal (plist-get option :id) "reasoning_effort")
                        (equal (plist-get option :type) "select")))
                 config-options)))

(defun lispm-desktop-deepseek--select-reasoning-value (option effort)
  "Return the exact value in OPTION selecting EFFORT, or nil."
  (let ((values nil))
    (cl-labels ((visit (entries)
                  (when (listp entries)
                    (dolist (entry entries)
                      (cond
                       ((stringp entry)
                        (push entry values))
                       ((listp entry)
                        (cond
                         ((stringp (plist-get entry :value))
                          (push (plist-get entry :value) values))
                         ((listp (plist-get entry :options))
                          (visit (plist-get entry :options))))))))))
      (visit (plist-get option :options)))
    (and (stringp effort)
         (seq-find (lambda (value) (equal value effort)) values))))

(defun lispm-desktop-deepseek--projcache-last-model (id)
  "Return the saved model selection plist of session ID, or nil."
  (let ((file (and (stringp id) (lispm-desktop-deepseek--projcache-file id))))
    (when (and file (file-exists-p file))
      (condition-case nil
          (let* ((doc (lispm-desktop-deepseek--read-json-file file))
                 (rows (plist-get (plist-get doc :record) :rows))
                 (selection (lispm-desktop-deepseek--row-val rows :modelSelection)))
            (and (listp selection)
                 (let ((pending (plist-get selection :pending)))
                   (or (and (listp pending) (plist-member pending :provider)
                            pending)
                       (plist-get selection :lastUsed)))))
        (error nil)))))

(defun lispm-desktop-deepseek--projcache-saved-model-p (id)
  "Return non-nil when session ID saved a model selection to keep."
  (let ((selection (lispm-desktop-deepseek--projcache-last-model id)))
    (and (listp selection)
         (plist-member selection :provider)
         (plist-member selection :model)
         t)))

(defun lispm-desktop-deepseek--projcache-saved-reasoning-p (id)
  "Return non-nil when session ID saved an explicit reasoning effort."
  (let ((selection (lispm-desktop-deepseek--projcache-last-model id)))
    (and (listp selection)
         (plist-member selection :reasoningEffort))))

(defun lispm-desktop-deepseek--configure-reasoning (client result done timeout)
  "Select the configured reasoning effort for CLIENT after ACP RESULT.
Call DONE with RESULT, with its config options updated when the effort
was selected.  A missing option, an unsupported level or a failed
request leaves the session as the server made it."
  (let* ((effort lispm-desktop-deepseek-reasoning-effort)
         (session-id (or (plist-get result :sessionId)
                         (and (lispm-acp-client-p client)
                              (lispm-acp-client-session-id client))))
         (option (and effort
                      (lispm-desktop-deepseek--reasoning-option
                       (plist-get result :configOptions)))))
    (if (or (null effort) (null session-id) (null option))
        (funcall done result)
      (let* ((current (plist-get option :currentValue))
             (value (lispm-desktop-deepseek--select-reasoning-value
                     option effort)))
        (if (or (null value)
                (and (stringp current)
                     (equal current effort)))
            (funcall done result)
          (condition-case nil
              (lispm-acp-request
               client "session/set_config_option"
               `((sessionId . ,session-id)
                 (configId . "reasoning_effort")
                 (value . ,value))
               (lambda (response)
                 (let ((updated (copy-sequence result)))
                   (when (and (listp response)
                              (plist-member response :configOptions))
                     (setq updated
                           (plist-put updated :configOptions
                                      (plist-get response :configOptions))))
                   (funcall done updated)))
               (lambda (_error)
                 (funcall done result))
               timeout)
            (error (funcall done result))))))))

(defun lispm-desktop-deepseek--configure-session (client result done timeout)
  "Select the configured model and reasoning effort for CLIENT after ACP RESULT.
Call DONE with RESULT, with its config options updated when a selection
was made.  A missing option or failed request leaves the session as
the server made it."
  (let* ((desired (lispm-desktop-deepseek--default-model))
         (session-id (or (plist-get result :sessionId)
                         (and (lispm-acp-client-p client)
                              (lispm-acp-client-session-id client))))
         (option (and desired
                      (lispm-desktop-deepseek--model-option
                       (plist-get result :configOptions))))
         (finish (lambda (value)
                   (lispm-desktop-deepseek--configure-reasoning
                    client value done timeout))))
    (if (or (null desired) (null session-id) (null option))
        (funcall finish result)
      (pcase-let ((`(,provider ,model) desired))
        (let* ((current (plist-get option :currentValue))
               (value (lispm-desktop-deepseek--select-option-value
                       option provider model)))
          (if (or (null value)
                  (and (stringp current)
                       (lispm-desktop-deepseek--value-matches-p
                        current provider model)))
              (funcall finish result)
            (condition-case nil
                (lispm-acp-request
                 client "session/set_config_option"
                 `((sessionId . ,session-id)
                   (configId . "model")
                   (value . ,value))
                 (lambda (response)
                   (let ((updated (copy-sequence result)))
                     (when (and (listp response)
                                (plist-member response :configOptions))
                       (setq updated
                             (plist-put updated :configOptions
                                        (plist-get response :configOptions))))
                     (funcall finish updated)))
                 (lambda (_error)
                   (funcall finish result))
                 timeout)
              (error (funcall finish result)))))))))

(defun lispm-desktop-deepseek--record-new-session-opened (client)
  "Record the opening time of CLIENT's live DeepSeek Harness buffer, if any.
`lispm-agents-new' calls `lispm-agents-opened-buffer' before the ACP
server has named the session, so that call has no session id to record.
Once `session/new' answers and the session is named, record it here."
  (let ((buffer
         (seq-find
          (lambda (buffer)
            (and (lispm-agents-acp-buffer-p
                  buffer lispm-desktop-deepseek-agent)
                 (let ((sess (buffer-local-value
                              'lispm-agents-acp--session buffer)))
                   (and sess
                        (eq (lispm-agents-acp-session-client sess) client)))))
          (buffer-list))))
    (when buffer
      (lispm-agents-opened-buffer
       lispm-desktop-deepseek-agent buffer
       (or (buffer-local-value 'lispm-agents-buffer-launched buffer)
           (float-time))))))

(defun lispm-desktop-deepseek--session-new-advice
    (original client cwd &optional mcp-servers on-session on-error timeout)
  "Call ORIGINAL `lispm-acp-session-new' for CLIENT, then set its default model.
CWD, MCP-SERVERS, ON-SESSION, ON-ERROR, and TIMEOUT are passed through.
Only DeepSeek Harness sessions get the configured default model; other
agents' sessions are made as ORIGINAL makes them."
  (if (not (lispm-desktop-deepseek--client-p client))
      (funcall original client cwd mcp-servers on-session on-error timeout)
    (funcall original
             client cwd mcp-servers
             (lambda (result)
               (lispm-desktop-deepseek--configure-session
                client result
                (lambda (updated)
                  (when on-session (funcall on-session updated))
                  (lispm-desktop-deepseek--record-new-session-opened client))
                timeout))
             on-error timeout)))

(defun lispm-desktop-deepseek--session-load-advice
    (original client session-id cwd &optional mcp-servers on-session on-error timeout)
  "Call ORIGINAL `lispm-acp-session-load', using `session/resume' if needed.
DeepSeek Harness's ACP server advertises `session/resume' rather than
`session/load'; for it, when it has no `session/load', load SESSION-ID
through `session/resume' and apply the default model only to sessions
without a saved model selection.  CWD, MCP-SERVERS, ON-SESSION,
ON-ERROR, and TIMEOUT are passed through."
  (if (not (and (lispm-desktop-deepseek--client-p client)
                (not (lispm-desktop-deepseek--supports-load-p client))
                (lispm-desktop-deepseek--supports-resume-p client)))
      (funcall original client session-id cwd mcp-servers on-session on-error timeout)
    (lispm-acp-request
     client "session/resume"
     `((sessionId . ,session-id)
       (cwd . ,(directory-file-name (expand-file-name cwd)))
       (mcpServers . ,(vconcat (or mcp-servers nil))))
     (lambda (result)
       (setf (lispm-acp-client-session-id client) session-id)
       (lispm-acp--set-state client 'ready)
       (let ((res (or result '())))
         (if (lispm-desktop-deepseek--projcache-saved-model-p session-id)
             (if (lispm-desktop-deepseek--projcache-saved-reasoning-p session-id)
                 (when on-session (funcall on-session res))
               (lispm-desktop-deepseek--configure-reasoning
                client res
                (lambda (updated)
                  (when on-session (funcall on-session updated)))
                timeout))
           (lispm-desktop-deepseek--configure-session
            client res
            (lambda (updated)
              (when on-session (funcall on-session updated)))
            timeout))))
     on-error timeout)))

(defun lispm-desktop-deepseek--install-advice ()
  "Install the DeepSeek ACP session adjustments once."
  (unless (advice-member-p #'lispm-desktop-deepseek--session-new-advice
                           'lispm-acp-session-new)
    (advice-add 'lispm-acp-session-new :around
                #'lispm-desktop-deepseek--session-new-advice))
  (unless (advice-member-p #'lispm-desktop-deepseek--session-load-advice
                           'lispm-acp-session-load)
    (advice-add 'lispm-acp-session-load :around
                #'lispm-desktop-deepseek--session-load-advice)))

;;;; Typed prompt in ACP buffers

(defvar-local lispm-desktop-deepseek--acp-transcript-end nil
  "Marker at the end of an ACP buffer's transcript, before its typed prompt.")
(defvar-local lispm-desktop-deepseek--acp-input-start nil
  "Marker at the start of an ACP buffer's typed prompt input.")
(defvar-local lispm-desktop-deepseek--acp-render-state nil
  "State of the last rendered ACP transcript item in this buffer.
It is `thought' while an `agent_thought_chunk' run is being rendered and
nil otherwise.")
(put 'lispm-desktop-deepseek--acp-transcript-end 'permanent-local t)
(put 'lispm-desktop-deepseek--acp-input-start 'permanent-local t)
(put 'lispm-desktop-deepseek--acp-render-state 'permanent-local t)

(defun lispm-desktop-deepseek--acp-input-p ()
  "Return non-nil when point is in an ACP buffer's typed prompt."
  (and (markerp lispm-desktop-deepseek--acp-input-start)
       (marker-position lispm-desktop-deepseek--acp-input-start)
       (>= (point) (marker-position lispm-desktop-deepseek--acp-input-start))))

(defun lispm-desktop-deepseek--acp-input ()
  "Return the text typed in an ACP buffer's prompt."
  (if (and (markerp lispm-desktop-deepseek--acp-input-start)
           (marker-position lispm-desktop-deepseek--acp-input-start))
      (buffer-substring-no-properties
       (marker-position lispm-desktop-deepseek--acp-input-start)
       (point-max))
    ""))

(defun lispm-desktop-deepseek--acp-self-insert ()
  "Type a character at the end of an ACP buffer's transcript."
  (interactive)
  (unless (lispm-desktop-deepseek--acp-input-p)
    (goto-char (point-max)))
  (call-interactively #'self-insert-command))

(defun lispm-desktop-deepseek--acp-newline ()
  "Insert a newline in an ACP buffer's typed prompt."
  (interactive)
  (unless (lispm-desktop-deepseek--acp-input-p)
    (goto-char (point-max)))
  (insert "\n"))

(defun lispm-desktop-deepseek--acp-backspace ()
  "Delete the character before point in an ACP buffer's typed prompt."
  (interactive)
  (unless (lispm-desktop-deepseek--acp-input-p)
    (goto-char (point-max)))
  (when (and (markerp lispm-desktop-deepseek--acp-input-start)
             (> (point) (marker-position lispm-desktop-deepseek--acp-input-start)))
    (delete-region (1- (point)) (point))))

(defun lispm-desktop-deepseek--acp-delete-char ()
  "Delete the character after point in an ACP buffer's typed prompt."
  (interactive)
  (unless (lispm-desktop-deepseek--acp-input-p)
    (goto-char (point-max)))
  (when (< (point) (point-max))
    (delete-region (point) (1+ (point)))))

(defun lispm-desktop-deepseek--acp-yank ()
  "Insert the clipboard or kill ring at the end of an ACP prompt."
  (interactive)
  (unless (lispm-desktop-deepseek--acp-input-p)
    (goto-char (point-max)))
  (call-interactively #'yank))

(defun lispm-desktop-deepseek--acp-beginning-of-line ()
  "Move to the beginning of the line in an ACP buffer's typed prompt."
  (interactive "^")
  (if (lispm-desktop-deepseek--acp-input-p)
      (goto-char (max (line-beginning-position)
                      (marker-position lispm-desktop-deepseek--acp-input-start)))
    (move-beginning-of-line nil)))

(defun lispm-desktop-deepseek--acp-submit ()
  "Send the text typed in an ACP buffer's prompt."
  (interactive)
  (let* ((start (and (markerp lispm-desktop-deepseek--acp-input-start)
                     (marker-position lispm-desktop-deepseek--acp-input-start)))
         (raw (if start (buffer-substring-no-properties start (point-max)) ""))
         (text (string-trim raw)))
    (if (string-empty-p text)
        (goto-char (point-max))
      (let ((inhibit-read-only t))
        (delete-region start (point-max)))
      (goto-char (point-max))
      (condition-case err
          (lispm-agents-acp-deliver (current-buffer) text)
        (error
         (let ((inhibit-read-only t))
           (goto-char (point-max))
           (insert raw))
         (signal (car err) (cdr err)))))))

(defvar-keymap lispm-desktop-deepseek--acp-input-mode-map
  :doc "Keymap of the typed prompt in ACP agent buffers."
  "<remap> <self-insert-command>" #'lispm-desktop-deepseek--acp-self-insert
  "RET" #'lispm-desktop-deepseek--acp-submit
  "S-<return>" #'lispm-desktop-deepseek--acp-newline
  "M-RET" #'lispm-desktop-deepseek--acp-newline
  "C-j" #'lispm-desktop-deepseek--acp-newline
  "DEL" #'lispm-desktop-deepseek--acp-backspace
  "<backspace>" #'lispm-desktop-deepseek--acp-backspace
  "<delete>" #'lispm-desktop-deepseek--acp-delete-char
  "C-a" #'lispm-desktop-deepseek--acp-beginning-of-line
  "C-y" #'lispm-desktop-deepseek--acp-yank)

(dotimes (code (- 127 32))
  (define-key lispm-desktop-deepseek--acp-input-mode-map
    (vector (+ 32 code))
    #'lispm-desktop-deepseek--acp-self-insert))

(define-minor-mode lispm-desktop-deepseek--acp-input-mode
  "Type at the bottom of an ACP agent buffer and press RET to send."
  :init-value nil
  :lighter nil
  :keymap lispm-desktop-deepseek--acp-input-mode-map)

(defvar lispm-desktop-deepseek--acp-input-mode-map-alist
  `((lispm-desktop-deepseek--acp-input-mode .
     ,lispm-desktop-deepseek--acp-input-mode-map)))

(add-to-list 'emulation-mode-map-alists
             'lispm-desktop-deepseek--acp-input-mode-map-alist)

(defun lispm-desktop-deepseek--acp-keys-first ()
  "Put the ACP prompt keymap first among the emulation keymaps, over Evil's."
  (setq emulation-mode-map-alists
        (cons 'lispm-desktop-deepseek--acp-input-mode-map-alist
              (delq 'lispm-desktop-deepseek--acp-input-mode-map-alist
                    emulation-mode-map-alists))))

(defun lispm-desktop-deepseek--acp-enable-input ()
  "Enable the typed prompt keys in the current ACP buffer."
  (setq buffer-read-only nil)
  (setq-local lispm-desktop-paste-function
              (lambda (text)
                (unless (lispm-desktop-deepseek--acp-input-p)
                  (goto-char (point-max)))
                (insert-for-yank text)))
  (lispm-desktop-deepseek--acp-input-mode 1)
  (lispm-desktop-deepseek--acp-keys-first))

(defun lispm-desktop-deepseek--acp-composer-setup ()
  "Add a typed prompt below the transcript of the current ACP buffer."
  (when (derived-mode-p 'lispm-agents-acp-mode)
    (unless (markerp lispm-desktop-deepseek--acp-input-start)
      (let ((inhibit-read-only t)
            (prompt-start (point-max)))
        (goto-char prompt-start)
        (unless (or (bobp) (bolp))
          (insert "\n"))
        (setq prompt-start (point))
        (insert (propertize "λ >> " 'face 'bold 'read-only t
                            'front-sticky '(read-only)
                            'rear-nonsticky '(read-only)))
        (setq lispm-desktop-deepseek--acp-transcript-end
              (copy-marker prompt-start t)
              lispm-desktop-deepseek--acp-input-start
              (copy-marker (point) nil))
        (when (> prompt-start (point-min))
          (add-text-properties (point-min) prompt-start
                               '(read-only t front-sticky (read-only)
                                 rear-nonsticky (read-only))))
        (goto-char (point-max))))
    (lispm-desktop-deepseek--acp-enable-input)))

(defun lispm-desktop-deepseek--acp-thought-p (face)
  "Return non-nil when render FACE marks an ACP thought chunk."
  (or (eq face 'shadow)
      (eq face 'lispm-desktop-deepseek-thought)))

(defun lispm-desktop-deepseek--acp-bol-p ()
  "Return non-nil when point is at the beginning of a line or buffer."
  (or (bobp) (eq (char-before) ?\n)))

(defun lispm-desktop-deepseek--acp-insert-item (text face)
  "Insert one ACP render item TEXT with FACE at point.
Thought chunks are shown in `lispm-desktop-deepseek-thought' face,
introduced by a `✻ ' marker on their own line and followed by a newline
before the next answer text or tool line."
  (let ((start (point))
        (thought (lispm-desktop-deepseek--acp-thought-p face)))
    (if thought
        (progn
          (unless (eq lispm-desktop-deepseek--acp-render-state 'thought)
            (insert (if (lispm-desktop-deepseek--acp-bol-p) "✻ " "\n✻ "))
            (setq lispm-desktop-deepseek--acp-render-state 'thought))
          (insert text)
          (add-text-properties start (point)
                               (list 'face 'lispm-desktop-deepseek-thought)))
      (when (and (eq lispm-desktop-deepseek--acp-render-state 'thought)
                 (not (string-prefix-p "\n" text)))
        (let ((gap-start (point)))
          (insert "\n")
          (add-text-properties gap-start (point)
                               '(read-only t front-sticky (read-only)
                                 rear-nonsticky (read-only)))))
      (setq start (point)
            lispm-desktop-deepseek--acp-render-state nil)
      (insert text)
      (when face
        (add-text-properties start (point) (list 'face face))))
    (add-text-properties
     start (point)
     (if thought
         '(read-only t front-sticky (read-only)
           rear-nonsticky (face read-only))
       '(read-only t front-sticky (read-only)
         rear-nonsticky (read-only))))))

(defun lispm-desktop-deepseek--acp-flush-render-advice (original buffer)
  "Insert ACP BUFFER's pending render items before its typed prompt.
Call ORIGINAL when BUFFER has no typed prompt."
  (if (not (and (buffer-live-p buffer)
                (buffer-local-value 'lispm-desktop-deepseek--acp-transcript-end
                                    buffer)
                (lispm-agents-acp-buffer-p buffer)))
      (funcall original buffer)
    (let ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
      (when-let* ((timer (lispm-agents-acp-session-render-timer sess)))
        (cancel-timer timer)
        (setf (lispm-agents-acp-session-render-timer sess) nil))
      (when-let* ((items (nreverse (lispm-agents-acp-session-pending-render sess))))
        (setf (lispm-agents-acp-session-pending-render sess) nil)
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (save-excursion
              (goto-char lispm-desktop-deepseek--acp-transcript-end)
              (dolist (item items)
                (lispm-desktop-deepseek--acp-insert-item
                 (car item) (cdr item))))))))))

(defun lispm-desktop-deepseek--install-acp-composer ()
  "Give ACP agent buffers a typed prompt below their transcript."
  (unless (advice-member-p #'lispm-desktop-deepseek--acp-flush-render-advice
                           'lispm-agents-acp--flush-render)
    (advice-add 'lispm-agents-acp--flush-render :around
                #'lispm-desktop-deepseek--acp-flush-render-advice))
  (add-hook 'lispm-agents-acp-mode-hook
            #'lispm-desktop-deepseek--acp-composer-setup))

;;;; The agent

(defun lispm-agents-deepseek-harness-new (&optional directory)
  "Start a new DeepSeek Harness session in DIRECTORY."
  (interactive (list (lispm-agents-read-directory
                      lispm-desktop-deepseek-agent)))
  (lispm-agents-new lispm-desktop-deepseek-agent directory))

(defun lispm-desktop-deepseek--register-mode ()
  "Lay out DeepSeek Harness's ACP buffers as the desktop's sessions."
  (when (boundp 'lispm-desktop-conversation-modes)
    (add-to-list 'lispm-desktop-conversation-modes 'lispm-agents-acp-mode)))

(with-eval-after-load 'lispm-desktop-interface
  (lispm-desktop-deepseek--register-mode))

(defun lispm-desktop-setup-deepseek ()
  "Make DeepSeek Harness one of the editor's agents.
It runs `dsh --profile acp' over ACP, reads its sessions from its
projection cache, and takes part wherever the editor's agents do."
  (lispm-agents-acp-define
   lispm-desktop-deepseek-agent
   :name "DeepSeek Harness"
   :program "dsh"
   :args '("--profile" "acp")
   :key "d"
   :icon '(nerd-icons-codicon "nf-cod-sparkle" nil)
   :text-icon "✦"
   :built-in t
   :command #'lispm-agents-deepseek-harness-new)
  (let ((props (copy-sequence (lispm-agents-props lispm-desktop-deepseek-agent))))
    (setq props (plist-put props :sessions #'lispm-desktop-deepseek--sessions)
          props (plist-put props :rename #'lispm-desktop-deepseek--rename)
          props (plist-put props :files #'lispm-desktop-deepseek--session-files)
          props (plist-put props :transcript #'lispm-desktop-deepseek--transcript)
          props (plist-put props :resumable #'lispm-desktop-deepseek--resumable-p)
          props (plist-put props :short-id #'lispm-desktop-deepseek--short-id))
    (apply #'lispm-agents-define lispm-desktop-deepseek-agent props))
  (lispm-desktop-deepseek--install-advice)
  (lispm-desktop-deepseek--install-acp-composer)
  (lispm-desktop-deepseek--register-mode)
  lispm-desktop-deepseek-agent)

(provide 'lispm-desktop-deepseek)
;;; lispm-desktop-deepseek.el ends here
