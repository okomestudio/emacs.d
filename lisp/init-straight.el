;;; init-straight.el --- Straight Initialization  -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Use `straight' and `use-package' for package configuration.
;;
;; To update package repositories, run
;;
;;   M-x straight-pull-recipe-repositories
;;
;; To upgrade an individual package and its dependencies, run
;;
;;   M-x straight-pull-package-and-deps <package>
;;
;; To allow deterministic recovery of packages, freeze the current state:
;;
;;   M-x straight-freeze-version
;;
;; The version lock file will be at 'straight/versions/default.el'. To recover
;; packages using this file, run
;;
;;   M-x straight-thaw-versions
;;
;; The following utility commands are useful:
;;
;;   - `straight-visit-package' to browse the package source code
;;   - `straight-visit-package-website' to visit the package website
;;
;; Depending on the `straight-check-for-modifications' setting, the explicit
;; execution of
;;
;;   - M-x straight-rebuild-package
;;
;; on package modification may be necessary.
;;
;;; Code:

;; Some custom variables should be set before bootstrap:
(setopt straight-base-dir user-emacs-directory)

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el"
                         straight-base-dir))
      (bootstrap-version 7))  ; straight bootstrap version
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
	(url-retrieve-synchronously
         (concat "https://raw.githubusercontent.com/"
                 "radian-software/straight.el/develop/install.el")
	 'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(setopt straight-use-package-by-default t)

;; `straight-check-for-modifications': `straight' check for modifications, which
;; can occur at an inopportune timing and expensive. To minimize this check, we
;;
;;   - remove the `find-at-startup' and `find-when-checking' options
;;   - use the `watch-files' option
;;
;; For the latter option, github.com/watchexec/watchexec is required. For Debian
;; Trixie, watchexec-2.3.2-x86_64-unknown-linux-gnu.deb was installed
;; (2025-08-17).
(when (executable-find "watchexec")
  (setopt straight-check-for-modifications '(watch-files)))

;;; Override Recipes
;;
;; Provide custom recipes that should override defaults here to eliminate the
;; the need for the `:straight' keyword in `use-package'.

(pcase-dolist
    (`(,feature ,type ,host ,repo . ,others)
     `(( aio git github "skeeto/emacs-aio"
         ;; See https://github.com/skeeto/emacs-aio/issues/31.
         :fork (:host github :repo "kiennq/emacs-aio") )
       ( anki-editor git github "anki-editor/anki-editor"
         :fork ( :branch "anki-editor-cloze-mode") ) ; or "enable-file-based-note"
       ( atomic-chrome git github "KarimAziev/atomic-chrome" :flavor nil )
       ( bazel-mode git github "bazel-contrib/bazel.el" )
       ( blamer git github "artawower/blamer.el" )
       ( boem-weather git gitlab "boskoivanisevic/boem-weather" )
       ( cal-japan git github "kawabata/cal-japan" )
       ( company-tern file nil nil :fetcher url
         :url ,(file-name-concat
                "https://gist.githubusercontent.com"
                "okomestudio/de8c59960ce8f195ee0224de5db5a168/raw"
                "1193992ffeeca8193ebf459b377c27f628ac3246/company-tern.el") )
       ( compat git github "emacs-compat/compat"
         :fork ( :host github :repo "okomestudio/compat" :branch "dom-inner-text" ) )
       ( consult git github "minad/consult"
         :pre-build
         ;; Build info manual, which is missing by default:
         (("emacs" "-Q" "-batch" "-L" "./"
           "--visit" "README.org"
           "--funcall" "org-texinfo-export-to-texinfo")
          ("makeinfo" "consult.texi" "-o" "consult.info")
          ;; ("install-info" "consult.info" "dir")
          ) )
       ( csl-mode git github "okomestudio/emacs-csl-mode" )
       ( democratize git sourcehut "flandrew/democratize" )
       ( desktop-serde git github "okomestudio/desktop-serde.el" )
       ( do-this-now git github "okomestudio/do-this-now.el" )
       ( eaf git github "emacs-eaf/emacs-application-framework"
         :files ("*.el" "*.py" "core" "app" "*.json")
         :includes (eaf-browser eaf-pdf-viewer)
         :pre-build
         (("python" "install-eaf.py"
           "--install" "browser" "pdf-viewer" "--ignore-sys-deps")) )
       ( eat git codeberg "akib/emacs-eat"
         :files ("*.el" ("term" "term/*.el") "*.texi"
                 "*.ti" ("terminfo/e" "terminfo/e/*")
                 ("terminfo/65" "terminfo/65/*")
                 ("integration" "integration/*")
                 (:exclude ".dir-locals.el" "*-tests.el")) )
       ( eaw git github "hamano/locale-eaw" )
       ( eblook git github "okomestudio/eblook"
         ;; Need libeb16-dev and libz-dev.
         :pre-build (("autoreconf")
                     ("./configure"
                      ,(concat "--prefix=" (expand-file-name ".local" "~")))
                     ("make") ("make" "install")) )
       ( elfeed git github "emacs-elfeed/elfeed" )
       ( elisp-for-python git github "kickingvegas/elisp-for-python" )
       ( emacs-lisp-elements git github "protesilaos/emacs-lisp-elements" )
       ( flycheck git github "flycheck/flycheck" )
       ( flycheck-aspell-org git github "okomestudio/flycheck-aspell-org.el" )
       ( flycheck-languagetool git github "emacs-languagetool/flycheck-languagetool"
         :fork (:branch "json-payload") )
       ( flyover git github "konrad1977/flyover" )
       ( gptel-quick git github "karthink/gptel-quick" )
       ( greppu git github "okomestudio/greppu.el" )
       ( hatsuon git github "okomestudio/hatsuon.el"
         :files (:defaults "extensions/*") )
       ( help-shortdoc-example git github "buzztaiki/help-shortdoc-example.el" )
       ( indent-bars git github "jdtsmith/indent-bars" )
       ( kaomel git github "gicrisf/kaomel" :files ("*.el"))
       ( keychain-environment git github "tarsius/keychain-environment" )
       ( lookup git github "okomestudio/lookup"
         :pre-build
         ,(let ((dir (straight--repos-dir "lookup")))
            `(("./configure"
               ,(concat "--prefix=" (expand-file-name "dist" dir))
               ,(concat "--infodir=" (expand-file-name "dist/info" dir)))
              ("make")
              ("make" "install")))
         :files ("./dist/share/emacs/site-lisp/lookup/*.el"
                 "./dist/info/*") )
       ( lsp-booster git github "okomestudio/lsp-booster.el"
         :post-build (("make")) )
       ( lsp-bridge git github "manateelazycat/lsp-bridge"
         :files (:defaults "*.el"
                           "*.py"
                           "acm"
                           "core"
                           "langserver"
                           "multiserver"
                           "resources")
         :build (:not compile) )
       ( magit-difftastic git github "rschmukler/magit-difftastic" )
       ( magit-todos git github "alphapapa/magit-todos"
         :fork (:branch "use-nongreedy"))
       ( man-index git codeberg "imarko/man-index" )
       ( mozc git github "google/mozc"
         ;; NOTE(2025-03-04): Pin to a commit to avoid divergence of submodules
         ;; refs to cause dirty repo.
         :commit "14afac9728dd3f04e3d73633f4fa925d38589368" )
       ( mozc-isearch git github "iRi-E/mozc-el-extensions" )
       ( mozc-cand-posframe git github "akirak/mozc-posframe" )
       ( mozc-popup git github "d5884/mozc-popup"
         :fork (:branch "reduce-refresh") )
       ( mozc-posframe git github "derui/mozc-posframe"
         :fork (:branch "ok") )
       ( mulex git github "okomestudio/mulex" )
       ( ndlj git github "okomestudio/ndlj.el"
         :files (:defaults "*.el") )
       ( ok git github "okomestudio/ok.el" )
       ( ok-plural git github "okomestudio/ok-plural.el" )
       ( or-struktur git github "okomestudio/or-struktur" )
       ( or-zettel git github "okomestudio/or-zettel" )
       ( org-block-capf git github "xenodium/org-block-capf" )
       ( org-citeseeing git github "okomestudio/org-citeseeing" )
       ( org-dividers git github "okomestudio/org-dividers"
         :files (:defaults "images/*.svg") )
       ( org-excalidraw git github "4honor/org-excalidraw" )
       ( org-hide-drawers git github "krisbalintona/org-hide-drawers"
         :fork ( :branch "hide-comment" ) )
       ( org-id-ext git github "okomestudio/org-id-ext" )
       ( org-modern-indent git github "jdtsmith/org-modern-indent" )
       ( org-ok git github "okomestudio/org-ok"
         :files (:defaults "extensions/*") )
       ( org-roam git github "org-roam/org-roam"
         :files (:defaults "extensions/*" "org-roam-pkg.el")
         :fork (:branch "copy-entire-domoted-buffer") )
       ( org-roam-cjk git github "okomestudio/org-roam-cjk"
         :files (:defaults "extensions/*") )
       ( org-roam-fz git github "okomestudio/org-roam-fz" )
       ( org-roam-node-display-cache
         git github "okomestudio/org-roam-node-display-cache" )
       ( org-roam-ok git github "okomestudio/org-roam-ok"
         :files (:defaults "extensions/*") )
       ( org-transclusion git github "nobiot/org-transclusion"
         :pre-build (("sh" "-c" "cd ./docs && make org-transclusion.texi")
                     ("makeinfo" "./docs/org-transclusion.texi"
                      "-o" "./docs/org-transclusion.info")
                     ("install-info"
                      "./docs/org-transclusion.info" "./docs/dir")))
       ( paredit git github "emacsmirror/paredit" ) ; TODO(2026-08-28): remove when the paredit.org is up
       ( pomo-cat git github "kn66/pomo-cat.el"
         :files (:defaults "cat.png") )
       ( popup git github "auto-complete/popup-el"
         :fork ( :branch "master" ))
       ( powerthesaurus git github "doomelpa/powerthesaurus" )
       ( py-isort git github "paetzke/py-isort.el"
         ;; For https://github.com/paetzke/py-isort.el/pull/21
         :fork ( :host github
                 :repo "okomestudio/py-isort.el"
                 :branch "ts/provide-default-settings-path" ) )
       ( pydoc git github "statmobile/pydoc" )
       ( pydoc-plugins git github "okomestudio/emacs-pydoc-plugins"
         :files (:defaults "extensions/*") )
       ( pyenv git github "aiguofer/pyenv.el" )
       ( pyenv-mode git github "pythonic-emacs/pyenv-mode")
       ( pyimport git github "Wilfred/pyimport"
         :branch "master"
         :fork ( :host github
                 :repo "okomestudio/pyimport"
                 :branch "venv-support" )
         :files ("*.el" ("bin/make-imports.py" . "bin/make-imports.py")) )
       ( pymacs git github "Pymacs2/Pymacs"
         :post-build          ; see what install-pymacs.sh does
         (("pip" "install" "-U" "pyopenssl")
          ("pip" "install" "-e"
           ,(expand-file-name (straight--repos-dir "Pymacs")))) )
       ( python-sql-mode git github "okomestudio/python-sql-mode.el" )
       ( rainbow-csv git github "emacs-vs/rainbow-csv" )
       ( ropemacs git github "python-rope/ropemacs"
         :files nil
         :post-build
         (("pip" "install" "-U" "rope")
          ("pip" "install" "-e"
           ,(expand-file-name (straight--repos-dir "ropemacs")))) )
       ( scrollpanel git nil
         "https://seed.pipapo.org/z2hyKqTqB77vt7UqsTgrqHkC83j8h.git"
         :local-repo "scrollpanel" )
       ( sql-upcase file nil nil :fetcher url
         :url ,(file-name-concat
                "https://raw.githubusercontent.com"
                "emacsmirror/emacswiki.org/master/sql-upcase.el") )
       ( tesseract git github "SebastianMeisel/tesseract.el" )
       ( time-zones git github "xenodium/time-zones")
       ( tooltipper git github "okomestudio/tooltipper.el" )
       ( treesit-fold git github "emacs-tree-sitter/treesit-fold" )
       ( typo git github "jorgenschaefer/typoel" )
       ( ultra-scroll git github "jdtsmith/ultra-scroll" )
       ( urbandict.el git github "okomestudio/urbandict.el" )
       ( webkit git github "akirakyle/emacs-webkit"
         :branch "main"
         :files (:defaults "*.js" "*.css" "*.so")
         :pre-build ("make") )
       ( worg git sourcehut "bzg/worg" )
       ( xht git sourcehut "flandrew/xht" )
       ( zotero git gitlab "fvdbeek/emacs-zotero"
         :fork ( :host gitlab :repo "okomestudio/emacs-zotero"
                 :branch "multibyte-support" ))))
  (straight-override-recipe
   `(,feature :type ,type :host ,host :repo ,repo ,@others)))

;;; Built-in Packages
;; To ensure the use of built-in version of a package, register it by name here.

(dolist
    (pkg
     '( ansi-color apropos auth-source autorevert
        browse-url
        cc-mode conf-mode css-mode
        desktop
        eglot elec-pair elisp-mode elp
        faces flyspell frame
        gnus gnus-art gnus-group gnus-sum
        help hideshow hippie-exp hl-line
        ibuffer image-mode indent info ispell
        jit-lock js json-ts-mode
        lisp
        markdown-ts-mode message mhtml-mode minibuffer mwheel
        nnfolder nxml-mode
        ob-C ob-core ob-dot ob-js ob-plantuml ob-python ob-shell ob-sql
        ob-sqlite ob-tangle
        org-agenda
        ox ox-latex ox-md
        pixel-scroll prog-mode project python
        recentf repeat
        save-place savehist sh-script
        toml-ts-mode tramp treesit
        which-key whitespace winner
        yaml-ts-mode ))
  (straight-override-recipe `(,pkg :type built-in)))

(provide 'init-straight)
;;; init-straight.el ends here
