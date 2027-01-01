;;; mojira-dispatch.el --- ※: a "do anything" prompt that reads Mojira shortcodes  -*- lexical-binding: t; -*-

;; Joe, 2026-11-13: "※ should behave in Emacs like M-: except instead of saying \"Eval: \" it
;; should say \"※ \" and instead of accepting Lisp it should accept Mojira shortcodes."
;; Design note: futon4/holes/missions/M-mojira.md, "A governed ~/code makes keyed access
;; possible".  Mojira itself is a code-server extension; this is its Emacs entry point.
;;
;; Shortcodes (first draft):
;;   p                  the Arxana browser's Patterns view (arxana://view/patterns)
;;   RET (empty)        the Arxana browser home (what ※ used to do)
;;   <n> [<kind>]       a futonN repo and a kind of thing in it (0, 1b, 2, 3c, 4, 5, 6, 7, ...);
;;   r <name> [<kind>]  any other repo by name.  Repos come from the ~/code allowlist.
;;                      <kind>: d docs and READMEs, h holes, m missions, t technotes,
;;                      s scripts; none = the repo itself.   e.g. "6 d", "3c m", "0".
;;   c 9 / x 9 / z 9 / k 9   the REPL buffer of claude-9 / codex-9 / zai-9 / kimi-9 (any number
;;                      with an open buffer; c 1 waits for RET while claude-1x buffers exist)
;;   c l / x l / ...    the last REPL of that kind: the one used most recently, other than
;;                      the buffer you are in ("xl" types as "x l" and acts at once)
;;   <n> l, r <name> l  the last file you visited in that repo, by any route
;;   l                  the last buffer (the one before this)
;;   "l" is a modal: it means "last" in whatever context the code before it names.
;;   arxana://...       open an Arxana URI directly
;;   ?                  this list
;;
;; A code that is complete and is not the start of a longer code acts at once, with no RET
;; ("p", "6 d", "?"); otherwise finish with RET ("6", "r p4ng", an arxana:// URI).
;;
;; Keys: <f9> and ※.  (<f9> used to insert ※; ※ used to open the Arxana browser home,
;; which is now "※ RET".)

(require 'cl-lib)
(require 'subr-x)
(require 'json)

;; The fixed codes, kinds and agent letters are shared with code-server Mojira (its : prompt):
;; one table, futon4/dev/mojira-codes.json, so a code added there applies in both places.
(defvar mojira-codes-file
  (expand-file-name "mojira-codes.json"
                    (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "The shared shortcode table (futon4/dev/mojira-codes.json).")

(defun mojira--table ()
  "The shared table as an alist, or nil if it cannot be read."
  (ignore-errors
    (let ((json-object-type 'alist) (json-array-type 'list) (json-key-type 'symbol))
      (json-read-file mojira-codes-file))))

(defvar mojira-allowlist-file
  (expand-file-name "~/code/futon0/system/zone/code-allowlist/allowlist.tsv")
  "The ~/code allowlist (name, kind, remote): the source of repo shortcodes.")

(defvar mojira-code-dir (expand-file-name "~/code/"))

(defvar mojira-hazel-intake-file
  (expand-file-name "~/storage/cascade-live/hazel-harness/paperprinter/intake.json")
  "Hazel intake used to derive family-room shortcodes such as `h z b 3'.")

(defvar mojira-cascade-manifest-file
  (expand-file-name "~/storage/cascade-live/cascade-live.dispatch.json")
  "Cascade Live's generated dispatch graph.")

(defun mojira--cascade-load ()
  (unless (fboundp 'mojira-cascade-codes)
    (load (expand-file-name "mojira-cascade.el" (file-name-directory mojira-codes-file)) nil t)))

(defun mojira--cascade-codes ()
  (mojira--cascade-load)
  (or (and (fboundp 'mojira-cascade-codes) (mojira-cascade-codes)) nil))

(defvar mojira-shortcodes nil
  "Fixed shortcodes: (CODE . FUNCTION), from the shared table (`mojira--load-table').
Repo shortcodes are derived from the allowlist.")

(defvar mojira-kinds
  '(("d" "docs and READMEs" docs)
    ("h" "holes" "holes")
    ("m" "missions" "holes/missions")
    ("t" "technotes" "holes/technotes" "technotes" "docs/technotes")
    ("s" "scripts" "scripts"))
  "KEY, label, then the paths tried in order (or the symbol `docs' for README* + docs/).
Replaced from the shared table when it can be read.")

(defvar mojira-agent-modals '(("l" . "last"))
  "Agent modals: \"c l\" is the last claude REPL.  From the shared table when readable.")

(defun mojira--load-table ()
  "Set the fixed codes, kinds, agent letters and modals from the shared table."
  (let ((tb (mojira--table)))
    (when tb
      (setq mojira-shortcodes
            (mapcar (lambda (c)
                      (let ((code (alist-get 'code c))
                            (label (alist-get 'label c))
                            (uri (alist-get 'uri (alist-get 'emacs c)))
                            (command (alist-get 'command (alist-get 'emacs c)))
                            (file (alist-get 'load (alist-get 'emacs c))))
                        (cons code
                              (cond
                               (uri (lambda () (mojira--open-uri uri)))
                               ;; An Emacs command, loaded from its file on first use
                               ;; (2026-11-17, for "v": the draft-variants view).
                               (command (lambda () (mojira--call-command command file)))
                               (t (lambda ()
                                    (user-error "※ %s (%s) works in code-server Mojira only" code label)))))))
                    (alist-get 'codes tb)))
      (setq mojira-kinds
            (mapcar (lambda (k)
                      (append (list (alist-get 'key k) (alist-get 'label k))
                              (if (eq (alist-get 'docs k) t) '(docs) (alist-get 'paths k))))
                    (alist-get 'kinds tb)))
      (setq mojira-agent-kinds
            (mapcar (lambda (a) (cons (alist-get 'key a) (alist-get 'kind a))) (alist-get 'agents tb)))
      (setq mojira-agent-modals
            (mapcar (lambda (m) (cons (alist-get 'key m) (alist-get 'label m))) (alist-get 'agent_modals tb))))))

(defvar mojira-history nil)

(defun mojira--repos ()
  "Alist of (KEY . NAME) for every repo on the allowlist."
  (when (file-exists-p mojira-allowlist-file)
    (with-temp-buffer
      (insert-file-contents mojira-allowlist-file)
      (let (out)
        (dolist (line (split-string (buffer-string) "\n" t))
          (let* ((cols (split-string line "\t"))
                 (name (car cols)))
            (when (equal (nth 1 cols) "repo")
              (push (cons (concat "r " name) name) out)
              (when (string-match "\\`futon\\([0-9][0-9a-z]*\\)\\'" name)
                (push (cons (match-string 1 name) name) out)))))
        out))))

(defun mojira--call-command (command file)
  "Call COMMAND (a name from the shared table), loading FILE first if needed."
  (let ((sym (intern command)))
    (unless (fboundp sym)
      (when file (load (expand-file-name file) nil t)))
    (if (fboundp sym)
        (call-interactively sym)
      (user-error "※ %s is not defined (looked in %s)" command (or file "nowhere")))))

(defun mojira--open-uri (uri)
  (unless (fboundp 'arxana-docbook-open-uri)
    (require 'arxana-docbook-ui nil t))
  (if (fboundp 'arxana-docbook-open-uri)
      (arxana-docbook-open-uri uri)
    (user-error "Arxana is not loaded; cannot open %s" uri)))

(defun mojira--open-kind (root kind)
  (let* ((spec (cdr (assoc kind mojira-kinds)))
         (paths (cdr spec)))
    (unless spec (user-error "Unknown kind %s (try ?)" kind))
    (if (eq (car paths) 'docs)
        (let ((files (append (file-expand-wildcards (expand-file-name "README*" root))
                             (and (file-directory-p (expand-file-name "docs" root))
                                  (list (expand-file-name "docs" root))))))
          (if files
              (dired (cons root (mapcar (lambda (f) (file-relative-name f root)) files)))
            (dired root)))
      (let ((dir (seq-find #'file-directory-p
                           (mapcar (lambda (p) (expand-file-name p root)) paths))))
        (if dir (dired dir) (user-error "%s has no %s" root (car spec)))))))

(defvar mojira-agent-kinds '(("c" . "claude") ("x" . "codex") ("z" . "zai") ("k" . "kimi"))
  "Agent shortcode letter -> agent kind.
REPL buffers are named *KIND-N* (*KIND-repl:KIND-N* before 2027).
Replaced from the shared table when it can be read.")

(defun mojira--agents ()
  "Alist of (CODE . BUFFER-NAME) for every open agent REPL buffer, e.g. (\"c 9\" . ...).
Also \"c l\" (and so on): the most recently used REPL of that kind other than the current
buffer, as `buffer-list' orders them."
  (let (out last)
    (dolist (b (buffer-list))
      (let ((n (buffer-name b)))
        (dolist (k mojira-agent-kinds)
          ;; *claude-9* since 2027-01-01; *claude-repl:claude-9* before.
          (when (string-match (format "\\`\\*\\(?:%s-repl:\\)?%s-\\([0-9]+\\)\\*\\'" (cdr k) (cdr k)) n)
            (push (cons (concat (car k) " " (match-string 1 n)) n) out)
            (when (and (not (eq b (current-buffer))) (not (assoc (car k) last)))
              (push (cons (car k) n) last))))))
    (when (assoc "l" mojira-agent-modals)
      (dolist (l last) (push (cons (concat (car l) " l") (cdr l)) out)))
    out))

(defun mojira--all-codes ()
  "Every complete shortcode: fixed codes, ?, l, repo keys, repo keys with a kind or l."
  (let ((codes (append (list "?") (mapcar #'car mojira-shortcodes)
                       (mojira--hazel-family-codes) (mojira--cascade-codes)
                       (mapcar #'car (mojira--agents)))))
    (when (assoc "l" mojira-agent-modals) (push "l" codes))
    (dolist (r (mojira--repos))
      (push (car r) codes)
      (when (assoc "l" mojira-agent-modals) (push (concat (car r) " l") codes))
      (dolist (k mojira-kinds) (push (concat (car r) " " (car k)) codes)))
    (append codes (mojira--context-help-codes codes))))

(defun mojira--context-help-codes (codes)
  "Return `PREFIX ?' codes for every command and intermediate PREFIX."
  (let (out)
    (dolist (code codes)
      (push (concat code " ?") out)
      (let ((words (split-string code " " t)))
        (dotimes (n (1- (length words)))
          (push (concat (string-join (seq-take words (1+ n)) " ") " ?") out))))
    (delete-dups out)))

(defun mojira--hazel-families ()
  "Return the sorted native family IDs present in Hazel's intake."
  (when (file-readable-p mojira-hazel-intake-file)
    (ignore-errors
      (let* ((json-object-type 'alist) (json-array-type 'list)
             (json-key-type 'symbol) (data (json-read-file mojira-hazel-intake-file)))
        (sort (delete-dups (delq nil (mapcar (lambda (row) (alist-get 'parent row))
                                             (alist-get 'items data))))
              #'string<)))))

(defun mojira--hazel-family-code (family)
  "Return the canonical spaced shortcode for FAMILY, or nil."
  (when (and (stringp family)
             (string-match "\\`\\([A-Za-z]+\\)\\([0-9]+\\)\\'" family))
    (format "h z %s %s" (downcase (match-string 1 family)) (match-string 2 family))))

(defun mojira--hazel-family-codes ()
  "Return canonical Hazel family-room codes derived from the intake."
  (delq nil (mapcar #'mojira--hazel-family-code (mojira--hazel-families))))

(defun mojira--hazel-family-from-code (code)
  "Resolve spaced or compact Hazel room CODE to its native family ID.
Accepts `h z b 3', `hzb3', and Joe's compact `h zhb2'."
  (let ((compact (downcase (replace-regexp-in-string "[[:space:]]+" "" code))))
    (when (string-match "\\`hzh?\\([a-z]+\\)\\([0-9]+\\)\\'" compact)
      (let ((family (concat (upcase (match-string 1 compact))
                            (match-string 2 compact))))
        (and (member family (mojira--hazel-families)) family)))))

(defun mojira--open-hazel-family (family)
  "Load the Hazel browser and open FAMILY."
  (unless (fboundp 'mojira-hazel-holes-family)
    (load (expand-file-name "~/code/futon4/dev/mojira-hazel-holes.el") nil t))
  (if (fboundp 'mojira-hazel-holes-family)
      (mojira-hazel-holes-family family)
    (user-error "Hazel family browser is unavailable")))

(defconst mojira--hazel-family-kinds
  '(("B" . "binding") ("D" . "discourse") ("L" . "locality")
    ("R" . "reference") ("T" . "truth") ("V" . "vocabulary"))
  "Plain-language names used by the PaperPrinter grammar ledger.")

(defun mojira--hazel-family-label (family)
  "Return a self-explanatory label for Hazel FAMILY."
  (let* ((letter (and (string-match "\\`\\([A-Z]+\\)" family)
                      (match-string 1 family)))
         (kind (or (cdr (assoc letter mojira--hazel-family-kinds)) "grammar"))
         (count (when (file-readable-p mojira-hazel-intake-file)
                  (ignore-errors
                    (let* ((json-object-type 'alist) (json-array-type 'list)
                           (json-key-type 'symbol)
                           (data (json-read-file mojira-hazel-intake-file)))
                      (seq-count (lambda (row) (equal family (alist-get 'parent row)))
                                 (alist-get 'items data)))))))
    (format "%s rules%s" kind (if count (format " · %d tracked" count) ""))))

(defun mojira--fixed-label (code)
  "Return the shared-table label for fixed CODE."
  (let ((row (seq-find (lambda (candidate) (equal code (alist-get 'code candidate)))
                       (alist-get 'codes (mojira--table)))))
    (and row (alist-get 'label row))))

(defun mojira--code-label (code)
  "Return a human label for CODE."
  (or (mojira--fixed-label code)
      (let ((family (mojira--hazel-family-from-code code)))
        (and family (mojira--hazel-family-label family)))
      (progn (mojira--cascade-load)
             (and (member code (mojira--cascade-codes))
                  (mojira-cascade-label code)))
      (let ((repo (cdr (assoc code (mojira--repos)))))
        (and repo (format "repository %s" repo)))
      code))

(defun mojira--context-entries (prefix)
  "Return immediate or leaf shortcode entries below PREFIX.
Each result is (CODE . LABEL); contextual help codes themselves are omitted."
  (let* ((prefix (string-trim prefix))
         (start (if (string-empty-p prefix) "" (concat prefix " ")))
         (codes (delete-dups
                 (append (mapcar #'car mojira-shortcodes)
                         (mojira--hazel-family-codes)
                         (mojira--cascade-codes)
                         (mapcar #'car (mojira--repos)))))
         (matches (seq-filter
                   (lambda (code)
                     (and (string-prefix-p start code)
                          (not (equal code prefix))))
                   codes)))
    (if matches
        (mapcar (lambda (code) (cons code (mojira--code-label code)))
                (sort matches #'string<))
      (when (member prefix codes)
        (list (cons prefix (mojira--code-label prefix)))))))

(defun mojira-context-help (prefix)
  "Show contextual shortcode help below PREFIX, using Hydra when available."
  (interactive "sMojira prefix: ")
  (let ((entries (mojira--context-entries prefix)))
    (unless entries (user-error "※ %s ?: no child shortcodes" prefix))
    (if (and (or (fboundp 'defhydra) (require 'hydra nil t))
             (fboundp 'defhydra))
        (let* ((title (if (string-empty-p prefix) "※" (format "※ %s" prefix)))
               (numbered (cl-mapcar (lambda (n entry) (list (number-to-string n) entry))
                                    (number-sequence 1 (length entries)) entries))
               (hint (concat "\n" title " contextual help\n\n"
                             (mapconcat
                              (lambda (pair)
                                (format "  _%s_  %-14s %s" (car pair)
                                        (cadr pair) (cdr (cadr pair))))
                              numbered "\n")
                             "\n\n  _q_  quit\n")))
          (when (fboundp 'mojira-context-hydra/body)
            (fmakunbound 'mojira-context-hydra/body))
          (eval `(defhydra mojira-context-hydra (:hint nil :color blue)
                   ,hint
                   ,@(mapcar
                      (lambda (pair)
                        (let ((key (car pair)) (code (car (cadr pair))))
                          `(,key (lambda () (interactive) (mojira-dispatch ,code)) nil)))
                      numbered)
                   ("q" nil "quit")))
          (mojira-context-hydra/body))
      (with-help-window "*※ contextual help*"
        (princ (format "※ %s contextual help\n\n" prefix))
        (dolist (entry entries)
          (princ (format "  %-16s %s\n" (car entry) (cdr entry))))))))

(defun mojira--last-file-in (root)
  "The file under ROOT visited most recently, by any route: a file buffer other than the
current one, in `buffer-list' (most recently used) order, else the newest `recentf' entry."
  (let ((root (file-name-as-directory (expand-file-name root))))
    (or (seq-some (lambda (b)
                    (let ((f (buffer-file-name b)))
                      (and f (not (eq b (current-buffer))) (string-prefix-p root (expand-file-name f)) f)))
                  (buffer-list))
        (and (boundp 'recentf-list)
             (seq-find (lambda (f) (string-prefix-p root (expand-file-name f))) recentf-list)))))

(defvar mojira--codes nil)

(defun mojira--maybe-exit ()
  "After a typed character: exit the ※ prompt if its contents are a complete code that starts
no longer one; otherwise insert a space if every code continuing the contents continues with
a space (so \"c\" becomes \"c \", \"6\" becomes \"6 \", but \"1\" stays, since \"1b\" exists)."
  (when (eq this-command 'self-insert-command)
    ;; A character that fits no code as typed, but would after a space ("1b" + "d"): add the space.
    (let* ((s (minibuffer-contents))
           (spaced (and (> (length s) 1) (not (string-match-p " \\'" (substring s 0 -1)))
                        (concat (substring s 0 -1) " " (substring s -1)))))
      (when (and spaced
                 (not (seq-some (lambda (c) (string-prefix-p s c)) mojira--codes))
                 (seq-some (lambda (c) (string-prefix-p spaced c)) mojira--codes))
        (delete-char -1)
        (insert " " (substring s -1))))
    (let* ((s (minibuffer-contents))
           (longer (seq-filter (lambda (c) (and (not (equal c s)) (string-prefix-p s c)))
                               mojira--codes)))
      (cond
       ((and (member s mojira--codes) (null longer)) (exit-minibuffer))
       ((and longer (not (string-suffix-p " " s))
             (seq-every-p (lambda (c) (string-prefix-p (concat s " ") c)) longer))
        (insert " ")
        (mojira--hint (concat s " ")))
       (t (mojira--hint s))))))

(defun mojira--hint (s)
  "Show, after the ※ prompt's input S, what can come next: RET if S is a code, then the
possible next characters."
  (let* ((next (delete-dups
                (delq nil (mapcar (lambda (c)
                                    (and (string-prefix-p s c) (> (length c) (length s))
                                         (let ((ch (substring c (length s) (1+ (length s)))))
                                           (if (equal ch " ") nil ch))))
                                  mojira--codes))))
         (parts (append (and (member (string-trim-right s) mojira--codes)
                             (list (format "RET %s" (string-trim-right s))))
                        (and next (list (string-join (sort next #'string<) " "))))))
    (when parts
      (minibuffer-message "  [%s]" (string-join parts " | ")))))

(defun mojira--read ()
  (mojira--load-table)
  (setq mojira--codes (mojira--all-codes))
  (minibuffer-with-setup-hook
      (lambda () (add-hook 'post-command-hook #'mojira--maybe-exit nil t))
    (read-string "※ " nil 'mojira-history)))

(defun mojira-help ()
  "Show the shortcodes."
  (interactive)
  (with-help-window "*※ shortcodes*"
    (princ "※ shortcodes\n\n  p        Arxana Patterns view\n  RET      Arxana browser home\n")
    (princ "  arxana://...  open an Arxana URI\n\n  <n> [<kind>]       e.g. 6 d, 3c m, 0 RET\n  r <name> [<kind>]  other repos, e.g. r p4ng RET\n\n  kinds:\n")
    (dolist (k mojira-kinds) (princ (format "    %s  %s\n" (car k) (cadr k))))
    (princ "\n  agents: c N claude, x N codex, z N zai, k N kimi (open REPL buffers)\n")
    (princ "          c l, x l, ... the last REPL of that kind (other than this buffer)\n")
    (princ "\n  l: last, in the context before it.  6 l  the last file you visited in futon6;\n")
    (princ "     l alone  the last buffer\n")
    (princ (format "\n  shared with code-server Mojira (its : prompt): %s\n" mojira-codes-file))
    (princ "\n  repos:\n")
    (dolist (r (sort (mojira--repos) (lambda (a b) (string< (car a) (car b)))))
      (unless (string-prefix-p "r " (car r)) (princ (format "    %-4s %s\n" (car r) (cdr r)))))))

(defun mojira-dispatch (code)
  "Read a Mojira shortcode at the ※ prompt and act on it."
  (interactive (list (mojira--read)))
  (let* ((code (string-trim code))
         (words (split-string code " " t))
         (fixed (cdr (assoc code mojira-shortcodes)))
         (hazel-family (mojira--hazel-family-from-code code))
         (cascade (member code (mojira--cascade-codes)))
         (help-prefix (and (string-match "\\`\\(.*?\\)\\s-*\\?\\'" code)
                           (string-trim (match-string 1 code))))
         (named (equal (car words) "r"))
         (key (if named (string-join (seq-take words 2) " ") (car words)))
         (kind (nth (if named 2 1) words))
         (repo (and key (cdr (assoc key (mojira--repos))))))
    (cond
     ((string-empty-p code)
      (if (fboundp 'arxana-browser-home) (arxana-browser-home) (mojira--open-uri "arxana://view/home")))
     ((equal code "?") (mojira-context-help ""))
     (help-prefix (mojira-context-help help-prefix))
     ((equal code "l") (switch-to-buffer (other-buffer (current-buffer) t)))
     ((assoc code (mojira--agents)) (pop-to-buffer (cdr (assoc code (mojira--agents)))))
     ((string-match "\\`[cxzk] \\([0-9]+\\|l\\)\\'" code)
      (user-error "※ %s: no open REPL buffer for that agent" code))
     (fixed (funcall fixed))
     (hazel-family (mojira--open-hazel-family hazel-family))
     (cascade (mojira-cascade-open code))
     ((string-prefix-p "arxana://" code) (mojira--open-uri code))
     ((and repo (equal kind "l"))
      (let ((f (mojira--last-file-in (expand-file-name repo mojira-code-dir))))
        (if f (find-file f) (user-error "※ %s: no file visited in %s yet" code repo))))
     (repo
      (let ((root (expand-file-name repo mojira-code-dir)))
        (if kind (mojira--open-kind root kind) (dired root))))
     (t (user-error "※ %s: unknown shortcode (try ?)" code)))))

(mojira--load-table)

(global-set-key (kbd "<f9>") #'mojira-dispatch)
(global-set-key (kbd "※") #'mojira-dispatch)

;; Hyper is the ※ key (Joe, 2026-12-28: "I don't actually have a key called any key").
;; H-<char> opens ※ with <char> already typed, so H-c 9 is ※ c 9 and H-p acts at once.
;; The character goes in as a typed event, so the prompt's own completion and spacing
;; (`mojira--maybe-exit') handle it exactly as if it had been typed after <f9>.  The
;; spoken form is "lizard ..." (voxterm/voxterm-commands.el).
(defun mojira-dispatch-hyper ()
  "Open the ※ prompt with the key pressed with Hyper already typed."
  (interactive)
  (let ((char (logand last-command-event (1- (ash 1 22)))))
    (setq unread-command-events (list char))
    (call-interactively #'mojira-dispatch)))

(dolist (char (string-to-list "0123456789abcdefghijklmnopqrstuvwxyz?"))
  (global-set-key (kbd (format "H-%c" char)) #'mojira-dispatch-hyper))

(provide 'mojira-dispatch)
;;; mojira-dispatch.el ends here
