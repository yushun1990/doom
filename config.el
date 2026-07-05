;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!


;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets. It is optional.
;; (setq user-full-name "John Doe"
;;       user-mail-address "john@doe.com")

;; Doom exposes five (optional) variables for controlling fonts in Doom:
;;
;; - `doom-font' -- the primary font to use
;; - `doom-variable-pitch-font' -- a non-monospace font (where applicable)
;; - `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;; - `doom-symbol-font' -- for symbols
;; - `doom-serif-font' -- for the `fixed-pitch-serif' face
;;
;; See 'C-h v doom-font' for documentation and more examples of what they
;; accept. For example:
;;
;;(setq doom-font (font-spec :family "Fira Code" :size 12 :weight 'semi-light)
;;      doom-variable-pitch-font (font-spec :family "Fira Sans" :size 13))
;;
;; If you or Emacs can't find your font, use 'M-x describe-font' to look them
;; up, `M-x eval-region' to execute elisp code, and 'M-x doom/reload-font' to
;; refresh your font settings. If Emacs still can't find your font, it likely
;; wasn't installed correctly. Font issues are rarely Doom issues!

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
(setq doom-theme 'doom-one)

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)

;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
(setq org-directory "~/org/")


;; Whenever you reconfigure a package, make sure to wrap your config in an
;; `with-eval-after-load' block, otherwise Doom's defaults may override your
;; settings. E.g.
;;
;;   (with-eval-after-load 'PACKAGE
;;     (setq x y))
;;
;; The exceptions to this rule:
;;
;;   - Setting file/directory variables (like `org-directory')
;;   - Setting variables which explicitly tell you to set them before their
;;     package is loaded (see 'C-h v VARIABLE' to look them up).
;;   - Setting doom variables (which start with 'doom-' or '+').
;;
;; Here are some additional functions/macros that will help you configure Doom.
;;
;; - `load!' for loading external *.el files relative to this one
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;; Alternatively, use `C-h o' to look up a symbol (functions, variables, faces,
;; etc).
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.


;;; ---------------------------------------------------------------------------
;;; rust-analyzer: switch active cargo features on the fly
;;; ---------------------------------------------------------------------------
;;   SPC m f   pick which features to activate  (multi-select from Cargo.toml)
;;             - space-separated prompt, already-active features hidden
;;   SPC m F   activate ALL features            (--all-features)
;; After changing, the rust-analyzer workspace is restarted so the new feature
;; set takes effect immediately.

(defun my/rust--parse-features (file)
  "Parse feature names from the [features] table in FILE."
  (when (and file (file-exists-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let (feats)
        (when (re-search-forward "^\\[features\\][ \t]*$" nil t)
          (forward-line 1)
          (while (and (not (eobp)) (not (looking-at-p "^\\[")))
            (when (looking-at "^[ \t]*\\([A-Za-z0-9_-]+\\)[ \t]*=")
              (push (match-string 1) feats))
            (forward-line 1)))
        (nreverse feats)))))

(defun my/rust--crate-name (file)
  "Return the package name declared in FILE, or its directory name."
  (let ((dirname (file-name-nondirectory
                  (directory-file-name (file-name-directory file)))))
    (if (and file (file-exists-p file))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (let (name)
            (when (re-search-forward "^\\[package\\][ \t]*$" nil t)
              (forward-line 1)
              (while (and (not (eobp)) (not (looking-at-p "^\\[")))
                (when (looking-at "^[ \t]*name[ \t]*=[ \t]*\"\\([^\"]+\\)\"")
                  (setq name (match-string 1)))
                (forward-line 1)))
            (or name dirname)))
      dirname)))

(defun my/rust--project-features ()
  "Collect features across every Cargo.toml in the project.
Return an alist (FEATURE . CRATE-NAME), de-duplicated by feature name."
  (when-let* ((root (or (when-let ((proj (project-current)))
                         (cdr proj))
                       (locate-dominating-file default-directory "Cargo.toml"))))
    (let ((files (condition-case nil
                     (directory-files-recursively
                      root "Cargo\\.toml\\'" nil
                      (lambda (d)
                        (not (equal (file-name-nondirectory
                                     (directory-file-name d))
                                    "target"))))
                   (error (directory-files root nil "Cargo\\.toml\\'"))))
          result)
      (dolist (f files)
        (let ((crate (my/rust--crate-name f)))
          (dolist (feat (my/rust--parse-features f))
            (push (cons feat crate) result))))
      (cl-remove-duplicates result :test #'equal :key #'car))))

(defun my/rust--restart-workspaces ()
  "Restart active rust-analyzer workspaces so new settings take effect."
  (when (fboundp 'lsp-workspaces)
    (dolist (ws (lsp-workspaces))
      (when (fboundp 'lsp-workspace-restart)
        (lsp-workspace-restart ws)))))

(defun my/rust-switch-cargo-features ()
  "Pick which cargo features rust-analyzer should activate.
Feature candidates are loaded from every Cargo.toml in the project.
The prompt is space-separated; already-active features are pre-filled,
and every feature you pick is removed from the candidate list on the
fly (so the list only shows what's still pickable). Edit the prompt to
drop any. Clears `all-features' so the selection takes effect."
  (interactive)
  (require 'lsp-rust)
  (let* ((feat-alist (my/rust--project-features))
         (all        (mapcar #'car feat-alist))
         (active     (append lsp-rust-features nil))
         (multi?     (> (length (delete-dups (mapcar #'cdr feat-alist))) 1))
         (annotated
          (mapcar (lambda (cell)
                    (cons (car cell)
                          (if (and multi? (cdr cell))
                              (format "(%s)" (cdr cell))
                            "")))
                  feat-alist))
         (table
          (lambda (string pred action)
            (if (eq action 'metadata)
                '(metadata)
              (let* ((full (condition-case nil (minibuffer-contents) (error "")))
                     (entered (split-string full crm-separator t))
                     (avail (cl-remove-if
                             (lambda (c) (member c entered))
                             all)))
                (complete-with-action action avail string pred)))))
         (chosen
          (let ((crm-separator "\\s-+"))
            (minibuffer-with-setup-hook
                (lambda ()
                  (setq-local completion-extra-properties
                              (list :annotation-function
                                    (lambda (cand)
                                      (cdr (assoc cand annotated))))))
              (completing-read-multiple
               "Activate features (SPC to add, RET to confirm): "
               table nil nil
               (mapconcat #'identity active " ")))))
         (vec (apply #'vector
                     (cl-remove-duplicates
                      (cl-remove-if
                       (lambda (s) (or (null s) (string-empty-p s)))
                       (mapcar #'string-trim chosen))
                      :test #'equal :from-end t))))
    (setq lsp-rust-features vec
          lsp-rust-all-features nil)
    (message "rust-analyzer features -> %s"
             (if (seq-empty-p vec) "(none)" (append vec nil))))
  (my/rust--restart-workspaces))

(defun my/rust-enable-all-features ()
  "Activate every cargo feature for rust-analyzer (--all-features)."
  (interactive)
  (require 'lsp-rust)
  (setq lsp-rust-all-features t)
  (message "rust-analyzer all-features: ON")
  (my/rust--restart-workspaces))

(after! rustic
  (map! :map rustic-mode-map
        :localleader
        :desc "active features"        "f" #'my/rust-switch-cargo-features
        :desc "activate all features"  "F" #'my/rust-enable-all-features))


;;; ---------------------------------------------------------------------------
;;; SPC SPC -> activate region (set mark)
;; ---------------------------------------------------------------------------
;; In this Doom, SPC SPC was projectile-find-file (M-x lives at SPC :).
;; projectile-find-file is still reachable via SPC p f, so this override is safe.
(map! :leader
      :desc "set mark (select region)" "SPC" #'set-mark-command)
