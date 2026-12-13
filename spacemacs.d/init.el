;; -*- mode: emacs-lisp; lexical-binding: t -*-
;; This file is loaded by Spacemacs at startup.
;; It must be stored in your home directory.

(defun dotspacemacs/layers ()
  "Layer configuration:
This function should only modify configuration layer settings."
  (setq-default
   ;; Base distribution to use. This is a layer contained in the directory
   ;; `+distribution'. For now available distributions are `spacemacs-base'
   ;; or `spacemacs'. (default 'spacemacs)
   dotspacemacs-distribution 'spacemacs

   ;; Lazy installation of layers (i.e. layers are installed only when a file
   ;; with a supported type is opened). Possible values are `all', `unused'
   ;; and `nil'. `unused' will lazy install only unused layers (i.e. layers
   ;; not listed in variable `dotspacemacs-configuration-layers'), `all' will
   ;; lazy install any layer that support lazy installation even the layers
   ;; listed in `dotspacemacs-configuration-layers'. `nil' disable the lazy
   ;; installation feature and you have to explicitly list a layer in the
   ;; variable `dotspacemacs-configuration-layers' to install it.
   ;; (default 'unused)
   dotspacemacs-enable-lazy-installation 'nil

   ;; If non-nil then Spacemacs will ask for confirmation before installing
   ;; a layer lazily. (default t)
   dotspacemacs-ask-for-lazy-installation t

   ;; List of additional paths where to look for configuration layers.
   ;; Paths must have a trailing slash (i.e. `~/.mycontribs/')
   dotspacemacs-configuration-layer-path '("/Users/jay/emacs/emacs-settings/spacemacs.d")

   ;; List of configuration layers to load.
   dotspacemacs-configuration-layers
   '(
     ;; ----------------------------------------------------------------
     ;; Example of useful layers you may want to use right away.
     ;; Uncomment some layer names and press `SPC f e R' (Vim style) or
     ;; `M-m f e R' (Emacs style) to install them.
     ;; ----------------------------------------------------------------

     ;; ag-general
     ;; ag-lang-tools
     auto-completion
     ;; better-defaults
     compleseus
     ;; chrome
     ;; deft
     ;; emoji
     ;; floobits
     ;; helm
     ;; html
     ;; ivy
     ;; jay
     ;; markdown
     ;; mu4e
     emacs-lisp
     mermaid
     ;; (multiple-cursors :variables multiple-cursors-backend 'mc)
     (org
      :defer
      :variables
      org-enable-roam-protocol t
      org-enable-roam-support t
      org-export-backends '(ascii html icalendar latex md)
                                        ; org-enable-hugo-support to

      :config
      (require 'ox-extra)
      (ox-extra-activate '(ignore-headlines))
      )
     osx
     ;; shell-scripts
     spell-checking
     syntax-checking ; this is the layer with flycheck
     ;; treemacs
     ;; typography
     ;; xkcd

     )
   ;; List of additional packages that will be installed without being wrapped
   ;; in a layer (generally the packages are installed only and should still be
   ;; loaded using load/require/use-package in the user-config section below in
   ;; this file). If you need some configuration for these packages, then
   ;; consider creating a layer. You can also put the configuration in
   ;; `dotspacemacs/user-config'. To use a local version of a package, use the
   ;; `:location' property: '(your-package :location "~/path/to/your-package/")
   ;; Also include the dependencies as they will not be resolved automatically.
   dotspacemacs-additional-packages '(
                                      amx
                                      affe
                                      atomic-chrome
                                      org-transclusion
                                      ctrlf
                                      web-mode
                                      ox-twbs
                                      mwim
                                      ;; beacon
                                      cape
                                      caps-lock
                                      captain
                                      ;; company
                                      consult-dir
                                      consult-org-roam
                                      ;; benchmark-init
                                      consult-projectile ;; searches filenames
                                      counsel
                                      counsel-fd
                                      counsel-projectile
                                      crux
                                      dash
                                      deadgrep
                                      define-word
                                      dired-narrow
                                      dired-quick-sort
                                      ;; dired-sort-menu
                                      discover-my-major
                                      emacsql
                                      ;; embark
                                      ;; epc
                                      ;; exec-path-from-shell
                                      expand-region
                                      f
                                      fancy-narrow
                                      fasd
                                      flyspell-lazy
                                      fountain-mode
                                      ;; frame-cmds
                                      fuzzy
                                      gcmh ;; The Garbage Collector Magic Hack
                                      google-this
                                      ;; helpful
                                      ;; ido-hacks
                                      jinx
                                      js2-mode
                                      ;; lister ;; (for delve)
                                      ;; magit
                                      markdown-mode
                                      maxframe
                                      multiple-cursors
                                      mw-thesaurus
                                      adaptive-wrap
                                      olivetti
                                      openwith
                                      orderless
                                      ;; org-ai
                                      org-autolist
                                      ;; org-bookmark-heading
                                      org-contrib
                                      ;; org-drill
                                      ;; org-fstree
                                      org-mac-link
                                      ;; org-pomodoro
                                      org-roam
                                      org-roam-ui
                                      ;; org-superstar
                                      ox-clip
                                      ;; ox-gfm
                                      ox-timeline
                                      ox-tufte
                                      palimpsest
                                      paredit
                                      peg
                                      persist
                                      point-stack
                                      popup
                                      ;; project-explorer
                                      projectile-ripgrep
                                      rainbow-mode
                                      ;; re-builder
                                      recentf
                                      ;; regex-tool
                                      rg
                                      ripgrep
                                      s
                                      ;; scratch
                                      ;; scratch-message
                                      ;;  sdcv
                                      ;; simple-httpd
                                      ;; stripe-buffer
                                        ; tabbar
                                      ;; tiny
                                      titlecase
                                      ts
                                      unfill
                                      wc-goal-mode
                                      wc-mode
                                      ;; web-mode
                                      with-editor
                                      wrap-region
                                      ;; xah-replace-pairs
                                      ox-json
                                      ;; ag
                                      auto-complete
                                      ;; blimp
                                      ;; bongo
                                      ;; command-log-mode
                                      ;; cyberpunk-theme
                                      ;; dired-hacks-utils
                                      ;; dired-single
                                      ;; early-init
                                      ;; emms
                                      ;; fastdef
                                      ;; focus
                                      ;; fountain-mode
                                      ;; frame-restore
                                      ;; gist
                                      ;; graphviz-dot-mode
                                      ;; imenu-list
                                      key-chord
                                      keyfreq
                                      ;; magit-section
                                      ;; mpv
                                      ;; multicolumn
                                      ;; nm
                                      ;; org-download
                                      ;; org-mime
                                      ;; org-noter
                                      ;; org-noter-pdftools
                                      ;; org-pdftools
                                      ;; org-sidebar
                                      ;; ox-epub
                                      ;; ox-twbs
                                      ;; plain-org-wiki
                                      ;; polymode
                                      ;; solarized-theme
                                      ;; spotify
                                      ;; sublime-themes
                                      ;; tldr
                                      ;; transcribe
                                      ;; websocket
                                      ;; writeroom-mode
                                      ;; wttrin
                                      ;; xml-rpc
                                      ;; yahoo-weather
                                      ;; zenburn-theme
                                      ;; zone
                                      ;; smex
                                      ;; org-web-tools dependencies
                                      compat
                                      esxml
                                      plz
                                      request
                                      ;; org-web-tools (local)
                                      (org-web-tools :location "/Users/jay/emacs/emacs-settings/org-web-tools-master/")
                                      )
   ;; A list of packages that cannot be updated.
   dotspacemacs-frozen-packages '(helm-make)

   ;; A list of packages that will not be installed and loaded.
   dotspacemacs-excluded-packages '(
                                    poetry
                                    vim-powerline
                                    auto-encryption-mode
                                    clean-aindent-mode
                                    company
                                    diff-auto-refine-mode
                                    diff-hl
                                    eldoc
                                    elisa
                                    electric-indent-mode
                                    evil-mode
                                    evil-escape
                                    evil-local
                                    evil-org
                                    evil-search-highlight-persist
                                    evil-surround
                                    eyebrowse
                                    global-undo-tree-mode
                                    evil-unimpaired
                                    exec-path-from-shell
                                    global-git-commit
                                    gnus
                                    helm
                                    highlight-indentation
                                    hl-line
                                    hs-mode
                                    ;; ivy
                                    info+
                                    info-plus
                                    notmuch
                                    org-download
                                    org-superstar
                                    org-timeblock
                                    popwin
                                    spaceline
                                    treemacs-icons-dired
                                    vterm
                                    vi-tilde-fringe
                                    volatile-highlights
                                    winner
                                    winner-mode-enable
                                    xterm-mouse
                                    xterm-mouse-mode

                                    savehist
                                    magit
                                    popup
                                    polymide
                                    )
   ;; Defines the behaviour of Spacemacs when installing packages.
   ;; Possible values are `used-only', `used-but-keep-unused' and `all'.
   ;; `used-only' installs only explicitly used packages and deletes any unused
   ;; packages as well as their unused dependencies. `used-but-keep-unused'
   ;; installs only the used packages but won't delete unused ones. `all'
   ;; installs *all* packages supported by Spacemacs and never uninstalls them.
   ;; (default is `used-only')
   dotspacemacs-install-packages 'used-but-keep-unused))

(defun dotspacemacs/init ()
  "Initialization:
This function is called at the very beginning of Spacemacs startup,
before layer configuration.
It should only modify the values of Spacemacs settings."
  ;; This setq-default sexp is an exhaustive list of all the supported
  ;; spacemacs settings.
  (setq-default
   ;; Maximum allowed time in seconds to contact an ELPA repository.
   ;; (default 5)
   dotspacemacs-elpa-timeout 5

   ;; Set `gc-cons-threshold' and `gc-cons-percentage' when startup finishes.
   ;; This is an advanced option and should not be changed unless you suspect
   ;; performance issues due to garbage collection operations.
   ;; (default '(100000000 0.1))
   dotspacemacs-gc-cons '(100000000 0.1)

   ;; Set `read-process-output-max' when startup finishes.
   ;; This defines how much data is read from a foreign process.
   ;; Setting this >= 1 MB should increase performance for lsp servers
   ;; in emacs 27.
   ;; (default (* 1024 1024))
   dotspacemacs-read-process-output-max (* 1024 1024)

   ;; If non-nil then Spacelpa repository is the primary source to install
   ;; a locked version of packages. If nil then Spacemacs will install the
   ;; latest version of packages from MELPA. Spacelpa is currently in
   ;; experimental state please use only for testing purposes.
   ;; (default nil)
   dotspacemacs-use-spacelpa nil

   ;; If non-nil then verify the signature for downloaded Spacelpa archives.
   ;; (default t)
   dotspacemacs-verify-spacelpa-archives t

   ;; If non-nil then spacemacs will check for updates at startup
   ;; when the current branch is not `develop'. Note that checking for
   ;; new versions works via git commands, thus it calls GitHub services
   ;; whenever you start Emacs. (default nil)
   dotspacemacs-check-for-update nil

   ;; If non-nil, a form that evaluates to a package directory. For example, to
   ;; use different package directories for different Emacs versions, set this
   ;; to `emacs-version'. (default 'emacs-version)
   ;; Emacs 29 uses elpa/develop; Emacs 31 keeps its own compiled packages in
   ;; elpa/31/develop. See docs/emacs-31-installation-plan.org.
   dotspacemacs-elpa-subdirectory '(if (>= emacs-major-version 31) "31" "")

   ;; One of `vim', `emacs' or `hybrid'.
   ;; `hybrid' is like `vim' except that `insert state' is replaced by the
   ;; `hybrid state' with `emacs' key bindings. The value can also be a list
   ;; with `:variables' keyword (similar to layers). Check the editing styles
   ;; section of the documentation for details on available variables.
   ;; (default 'vim)
   dotspacemacs-editing-style 'emacs

   ;; If non-nil show the version string in the Spacemacs buffer. It will
   ;; appear as (spacemacs version)@(emacs version)
   ;; (default t)
   dotspacemacs-startup-buffer-show-version t

   ;; Specify the startup banner. Default value is `official', it displays
   ;; the official spacemacs logo. An integer value is the index of text
   ;; banner, `random' chooses a random text banner in `core/banners'
   ;; directory. A string value must be a path to an image format supported
   ;; by your Emacs build.
   ;; If the value is nil then no banner is displayed. (default 'official)
   dotspacemacs-startup-banner 'official

   ;; Scale factor controls the scaling (size) of the startup banner. Default
   ;; value is `auto' for scaling the logo automatically to fit all buffer
   ;; contents, to a maximum of the full image height and a minimum of 3 line
   ;; heights. If set to a number (int or float) it is used as a constant
   ;; scaling factor for the default logo size.
   dotspacemacs-startup-banner-scale 'auto

   ;; List of items to show in startup buffer or an association list of
   ;; the form `(list-type . list-size)`. If nil then it is disabled.
   ;; Possible values for list-type are:
   ;; `recents' `recents-by-project' `bookmarks' `projects' `agenda' `todos'.
   ;; List sizes may be nil, in which case
   ;; `spacemacs-buffer-startup-lists-length' takes effect.
   ;; The exceptional case is `recents-by-project', where list-type must be a
   ;; pair of numbers, e.g. `(recents-by-project . (7 .  5))', where the first
   ;; number is the project limit and the second the limit on the recent files
   ;; within a project.
   dotspacemacs-startup-lists '((recents . 5)
                                (projects . 7))

   ;; True if the home buffer should respond to resize events. (default t)
   dotspacemacs-startup-buffer-responsive t

   ;; Show numbers before the startup list lines. (default t)
   dotspacemacs-show-startup-list-numbers t

   ;; The minimum delay in seconds between number key presses. (default 0.4)
   dotspacemacs-startup-buffer-multi-digit-delay 0.4

   ;; If non-nil, show file icons for entries and headings on Spacemacs home buffer.
   ;; This has no effect in terminal or if "nerd-icons" package or the font
   ;; is not installed. (default nil)
   dotspacemacs-startup-buffer-show-icons nil

   ;; Default major mode for a new empty buffer. Possible values are mode
   ;; names such as `text-mode'; and `nil' to use Fundamental mode.
   ;; (default `text-mode')
   dotspacemacs-new-empty-buffer-major-mode 'org-mode

   ;; Default major mode of the scratch buffer (default `text-mode')
   dotspacemacs-scratch-mode 'org-mode

   ;; If non-nil, *scratch* buffer will be persistent. Things you write down in
   ;; *scratch* buffer will be saved and restored automatically.
   dotspacemacs-scratch-buffer-persistent nil

   ;; If non-nil, `kill-buffer' on *scratch* buffer
   ;; will bury it instead of killing.
   dotspacemacs-scratch-buffer-unkillable nil

   ;; Initial message in the scratch buffer, such as "Welcome to Spacemacs!"
   ;; (default nil)
   dotspacemacs-initial-scratch-message nil

   ;; List of themes, the first of the list is loaded when spacemacs starts.
   ;; Press `SPC T n' to cycle to the next theme in the list (works great
   ;; with 2 themes variants, one dark and one light). A theme from external
   ;; package can be defined with `:package', or a theme can be defined with
   ;; `:location' to download the theme package, refer the themes section in
   ;; DOCUMENTATION.org for the full theme specifications.
   dotspacemacs-themes '(leuven
                         spacemacs-dark
                         spacemacs-light
                         zenburn
                         spacemacs-dark
                         spacemacs-light
                         monokai
                         zenburn

                         )

   ;; Set the theme for the Spaceline. Supported themes are `spacemacs',
   ;; `all-the-icons', `custom', `doom', `vim-powerline' and `vanilla'. The
   ;; first three are spaceline themes. `doom' is the doom-emacs mode-line.
   ;; `vanilla' is default Emacs mode-line. `custom' is a user defined themes,
   ;; refer to the DOCUMENTATION.org for more info on how to create your own
   ;; spaceline theme. Value can be a symbol or list with additional properties.
   ;; (default '(spacemacs :separator wave :separator-scale 1.5))
   dotspacemacs-mode-line-theme '(spacemacs :separator wave :separator-scale 1.5)

   ;; If non-nil the cursor color matches the state color in GUI Emacs.
   ;; (default t)
   dotspacemacs-colorize-cursor-according-to-state t

   ;; Default font or prioritized list of fonts. This setting has no effect when
   ;; running Emacs in terminal. The font set here will be used for `default' and
   ;; `fixed-pitch' faces. The `:size' can be specified as
   ;; a non-negative integer (pixel size), or a floating-point (point size).
   ;; Point size is recommended, because it's device independent. (default 10.0)
   dotspacemacs-default-font '("Monaco"
                               :size 14.0
                               :weight normal
                               :width normal)

   ;; Default icons font, it can be `all-the-icons' or `nerd-icons'.
   dotspacemacs-default-icons-font 'nerd-icons

   ;; The leader key (default "SPC")
   dotspacemacs-leader-key "SPC"

   ;; The key used for Emacs commands `M-x' (after pressing on the leader key).
   ;; (default "SPC")
   dotspacemacs-emacs-command-key "SPC"

   ;; The key used for Vim Ex commands (default ":")
   dotspacemacs-ex-command-key ":"

   ;; The leader key accessible in `emacs state' and `insert state'
   ;; (default "M-m")
   dotspacemacs-emacs-leader-key "]"
   ;; Major mode leader key is a shortcut key which is the equivalent of
   ;; pressing `<leader> m`. Set it to `nil` to disable it. (default ",")
   dotspacemacs-major-mode-leader-key ","

   ;; Major mode leader key accessible in `emacs state' and `insert state'.
   ;; (default "C-M-m" for terminal mode, "M-<return>" for GUI mode).
   ;; Thus M-RET should work as leader key in both GUI and terminal modes.
   ;; C-M-m also should work in terminal mode, but not in GUI mode.
   dotspacemacs-major-mode-emacs-leader-key (if window-system "<M-printscreen>" "C-M-m")

   ;; These variables control whether separate commands are bound in the GUI to
   ;; the key pairs `C-i', `TAB' and `C-m', `RET'.
   ;; Setting it to a non-nil value, allows for separate commands under `C-i'
   ;; and TAB or `C-m' and `RET'.
   ;; In the terminal, these pairs are generally indistinguishable, so this only
   ;; works in the GUI. (default nil)
   dotspacemacs-distinguish-gui-tab nil

   ;; Name of the default layout (default "Default")
   dotspacemacs-default-layout-name "Default"

   ;; If non-nil the default layout name is displayed in the mode-line.
   ;; (default nil)
   dotspacemacs-display-default-layout nil

   ;; If non-nil then the last auto saved layouts are resumed automatically upon
   ;; start. (default nil)
   dotspacemacs-auto-resume-layouts nil

   ;; If non-nil, auto-generate layout name when creating new layouts. Only has
   ;; effect when using the "jump to layout by number" commands. (default nil)
   dotspacemacs-auto-generate-layout-names nil

   ;; Size (in MB) above which spacemacs will prompt to open the large file
   ;; literally to avoid performance issues. Opening a file literally means that
   ;; no major mode or minor modes are active. (default is 1)
   dotspacemacs-large-file-size 1

   ;; Location where to auto-save files. Possible values are `original' to
   ;; auto-save the file in-place, `cache' to auto-save the file to another
   ;; file stored in the cache directory and `nil' to disable auto-saving.
   ;; (default 'cache)
   dotspacemacs-auto-save-file-location 'cache

   ;; Maximum number of rollback slots to keep in the cache. (default 5)
   dotspacemacs-max-rollback-slots 5

   ;; If non-nil, the paste transient-state is enabled. While enabled, after you
   ;; paste something, pressing `C-j' and `C-k' several times cycles through the
   ;; elements in the `kill-ring'. (default nil)
   dotspacemacs-enable-paste-transient-state nil

   ;; Which-key delay in seconds. The which-key buffer is the popup listing
   ;; the commands bound to the current keystroke sequence. (default 0.4)
   dotspacemacs-which-key-delay 0.4

   ;; Which-key frame position. Possible values are `right', `bottom' and
   ;; `right-then-bottom'. right-then-bottom tries to display the frame to the
   ;; right; if there is insufficient space it displays it at the bottom.
   ;; It is also possible to use a posframe with the following cons cell
   ;; `(posframe . position)' where position can be one of `center',
   ;; `top-center', `bottom-center', `top-left-corner', `top-right-corner',
   ;; `top-right-corner', `bottom-left-corner' or `bottom-right-corner'
   ;; (default 'bottom)
   dotspacemacs-which-key-position 'bottom

   ;; Control where `switch-to-buffer' displays the buffer. If nil,
   ;; `switch-to-buffer' displays the buffer in the current window even if
   ;; another same-purpose window is available. If non-nil, `switch-to-buffer'
   ;; displays the buffer in a same-purpose window even if the buffer can be
   ;; displayed in the current window. (default nil)
   dotspacemacs-switch-to-buffer-prefers-purpose nil

   ;; Make consecutive tab key presses after commands such as
   ;; `spacemacs/alternate-buffer' (SPC TAB) cycle through previous
   ;; buffers/windows/etc. Please see the option's docstring for more information.
   ;; Set the option to t in order to enable cycling for all current and
   ;; future cycling commands. Alternatively, choose a subset of the currently
   ;; supported commands: '(alternate-buffer alternate-window). (default nil)
   dotspacemacs-enable-cycling nil

   ;; Whether side windows (such as those created by treemacs or neotree)
   ;; are kept or minimized by `spacemacs/toggle-maximize-window' (SPC w m).
   ;; (default t)
   dotspacemacs-maximize-window-keep-side-windows t

   ;; If nil, no load-hints enabled. If t, enable the `load-hints' which will
   ;; put the most likely path on the top of `load-path' to reduce walking
   ;; through the whole `load-path'. It's an experimental feature to speedup
   ;; Spacemacs on Windows. Refer the FAQ.org "load-hints" session for details.
   dotspacemacs-enable-load-hints nil

   ;; If non-nil, enable the `package-quickstart' feature to avoid activating
   ;; all package autoloads one by one.
   ;; Requires building and maintaining a quickstart autoload file for all
   ;; installed packages.
   ;; Refer to the FAQ.org "package-quickstart" section for details.
   ;; (default nil)
   dotspacemacs-enable-package-quickstart nil

   ;; If non-nil a progress bar is displayed when spacemacs is loading. This
   ;; may increase the boot time on some systems and emacs builds, set it to
   ;; nil to boost the loading time. (default t)
   dotspacemacs-loading-progress-bar t

   ;; If non-nil the frame is fullscreen when Emacs starts up. (default nil)
   ;; (Emacs 24.4+ only)
   dotspacemacs-fullscreen-at-startup t

   ;; If non-nil `spacemacs/toggle-fullscreen' will not use native fullscreen.
   ;; Use to disable fullscreen animations in OSX. (default nil)
   dotspacemacs-fullscreen-use-non-native nil

   ;; If non-nil the frame is maximized when Emacs starts up.
   ;; Takes effect only if `dotspacemacs-fullscreen-at-startup' is nil.
   ;; (default t) (Emacs 24.4+ only)
   dotspacemacs-maximized-at-startup t

   ;; If non-nil the frame is undecorated when Emacs starts up. Combine this
   ;; variable with `dotspacemacs-maximized-at-startup' to obtain fullscreen
   ;; without external boxes. Also disables the internal border. (default nil)
   dotspacemacs-undecorated-at-startup nil

   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's active or selected.
   ;; Transparency can be toggled through `toggle-transparency'. (default 90)
   dotspacemacs-active-transparency 90

   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's inactive or deselected.
   ;; Transparency can be toggled through `toggle-transparency'. (default 90)
   dotspacemacs-inactive-transparency 90

   ;; A value from the range (0..100), in increasing opacity, which describes the
   ;; transparency level of a frame background when it's active or selected. Transparency
   ;; can be toggled through `toggle-background-transparency'. (default 90)
   dotspacemacs-background-transparency 90

   ;; If non-nil show the titles of transient states. (default t)
   dotspacemacs-show-transient-state-title t

   ;; If non-nil show the color guide hint for transient state keys. (default t)
   dotspacemacs-show-transient-state-color-guide t

   ;; If non-nil unicode symbols are displayed in the mode line.
   ;; If you use Emacs as a daemon and wants unicode characters only in GUI set
   ;; the value to quoted `display-graphic-p'. (default t)
   dotspacemacs-mode-line-unicode-symbols t

   ;; If non-nil smooth scrolling (native-scrolling) is enabled. Smooth
   ;; scrolling overrides the default behavior of Emacs which recenters point
   ;; when it reaches the top or bottom of the screen. (default t)
   dotspacemacs-smooth-scrolling nil

   ;; Show the scroll bar while scrolling. The auto hide time can be configured
   ;; by setting this variable to a number. (default t)
   dotspacemacs-scroll-bar-while-scrolling nil

   ;; Control line numbers activation.
   ;; If set to `t', `relative' or `visual' then line numbers are enabled in all
   ;; `prog-mode' and `text-mode' derivatives. If set to `relative', line
   ;; numbers are relative. If set to `visual', line numbers are also relative,
   ;; but only visual lines are counted. For example, folded lines will not be
   ;; counted and wrapped lines are counted as multiple lines.
   ;; This variable can also be set to a property list for finer control:
   ;; '(:relative nil
   ;; :visual nil
   ;; :disabled-for-modes dired-mode
   ;;                    doc-view-mode
   ;;                    markdown-mode
   ;;                    org-mode
   ;;                    pdf-view-mode
   ;;                    text-mode
   ;; :size-limit-kb 1000)
   ;; When used in a plist, `visual' takes precedence over `relative'.
   ;; (default nil)
   dotspacemacs-line-numbers nil

   ;; Code folding method. Possible values are `evil', `origami' and `vimish'.
   ;; (default 'evil)
   dotspacemacs-folding-method 'evil

   ;; If non-nil and `dotspacemacs-activate-smartparens-mode' is also non-nil,
   ;; `smartparens-strict-mode' will be enabled in programming modes.
   ;; (default nil)
   dotspacemacs-smartparens-strict-mode nil

   ;; If non-nil smartparens-mode will be enabled in programming modes.
   ;; (default t)
   dotspacemacs-activate-smartparens-mode nil

   ;; If non-nil pressing the closing parenthesis `)' key in insert mode passes
   ;; over any automatically added closing parenthesis, bracket, quote, etc...
   ;; This can be temporary disabled by pressing `C-q' before `)'.
   ;; Only effective when `dotspacemacs-activate-smartparens-mode' is non-nil.
   ;; Redundant when `smartparens-strict-mode' is enabled. (default nil)
   dotspacemacs-smart-closing-parenthesis t

   ;; Select a scope to highlight delimiters. Possible values are `any',
   ;; `current', `all' or `nil'. Default is `all' (highlight any scope and
   ;; emphasis the current one). (default 'all)
   dotspacemacs-highlight-delimiters 'all

   ;; If non-nil, start an Emacs server if one is not already running.
   ;; (default nil)
   dotspacemacs-enable-server t

   ;; Set the emacs server socket location.
   ;; If nil, uses whatever the Emacs default is, otherwise a directory path
   ;; like \"~/.emacs.d/server\". It has no effect if
   ;; `dotspacemacs-enable-server' is nil.
   ;; (default nil)
   dotspacemacs-server-socket-dir nil

   ;; If non-nil, advise quit functions to keep server open when quitting.
   ;; (default nil)
   dotspacemacs-persistent-server t

   ;; List of search tool executable names. Spacemacs uses the first installed
   ;; tool of the list. Supported tools are `rg', `ag', `ack' and `grep'.
   ;; (default '("rg" "ag" "ack" "grep"))
   dotspacemacs-search-tools '("rg" "ag" "ack" "grep")

   ;; The backend used for undo/redo functionality. Possible values are
   ;; `undo-redo', `undo-fu' and `undo-tree' see also `evil-undo-system'.
   ;; Note that saved undo history does not get transferred when changing
   ;; your undo system from or to undo-tree. (default `undo-redo')"
   dotspacemacs-undo-system 'undo-fu

   ;; Format specification for setting the frame title.
   ;; %a - the `abbreviated-file-name', or `buffer-name'
   ;; %t - `projectile-project-name'
   ;; %I - `invocation-name'
   ;; %S - `system-name'
   ;; %U - contents of $USER
   ;; %b - buffer name
   ;; %f - visited file name
   ;; %F - frame name
   ;; %s - process status
   ;; %p - percent of buffer above top of window, or Top, Bot or All
   ;; %P - percent of buffer above bottom of window, perhaps plus Top, or Bot or All
   ;; %m - mode name
   ;; %n - Narrow if appropriate
   ;; %z - mnemonics of buffer, terminal, and keyboard coding systems
   ;; %Z - like %z, but including the end-of-line format
   ;; If nil then Spacemacs uses default `frame-title-format' to avoid
   ;; performance issues, instead of calculating the frame title by
   ;; `spacemacs/title-prepare' all the time.
   ;; (default "%I@%S")
   dotspacemacs-frame-title-format "%I@%S"

   ;; Format specification for setting the icon title format
   ;; (default nil - same as frame-title-format)
   dotspacemacs-icon-title-format nil

   ;; Color highlight trailing whitespace in all prog-mode and text-mode derived
   ;; modes such as c++-mode, python-mode, emacs-lisp, html-mode, rst-mode etc.
   ;; (default t)
   dotspacemacs-show-trailing-whitespace nil

   ;; Delete whitespace while saving buffer. Possible values are `all'
   ;; to aggressively delete empty line and long sequences of whitespace,
   ;; `trailing' to delete only the whitespace at end of lines, `changed'to
   ;; delete only whitespace for changed lines or `nil' to disable cleanup.
   ;; The variable `global-spacemacs-whitespace-cleanup-modes' controls
   ;; which major modes have whitespace cleanup enabled or disabled
   ;; by default.
   ;; (default nil)
   dotspacemacs-whitespace-cleanup nil

   ;; If non-nil activate `clean-aindent-mode' which tries to correct
   ;; virtual indentation of simple modes. This can interfere with mode specific
   ;; indent handling like has been reported for `go-mode'.
   ;; If it does deactivate it here.
   ;; (default t)
   dotspacemacs-use-clean-aindent-mode t

   ;; Accept SPC as y for prompts if non-nil. (default nil)
   dotspacemacs-use-SPC-as-y nil

   ;; If non-nil shift your number row to match the entered keyboard layout
   ;; (only in insert state). Currently supported keyboard layouts are:
   ;; `qwerty-us', `qwertz-de' and `querty-ca-fr'.
   ;; New layouts can be added in `spacemacs-editing' layer.
   ;; (default nil)
   dotspacemacs-swap-number-row nil

   ;; Either nil or a number of seconds. If non-nil zone out after the specified
   ;; number of seconds. (default nil)
   dotspacemacs-zone-out-when-idle nil

   ;; Run `spacemacs/prettify-org-buffer' when
   ;; visiting README.org files of Spacemacs.
   ;; (default nil)
   dotspacemacs-pretty-docs nil

   ;; If nil the home buffer shows the full path of agenda items
   ;; and todos. If non-nil only the file name is shown.
   dotspacemacs-home-shorten-agenda-source nil

   ;; If non-nil then byte-compile some of Spacemacs files.
   dotspacemacs-byte-compile nil))

(defun dotspacemacs/user-env ()
  "Environment variables setup.
This function defines the environment variables for your Emacs session. By
default it calls `spacemacs/load-spacemacs-env' which loads the environment
variables declared in `~/.spacemacs.env' or `~/.spacemacs.d/.spacemacs.env'.
See the header of this file for more information."
  (spacemacs/load-spacemacs-env)
  )

(defun dotspacemacs/user-init ()
  "Initialization for user code:
This function is called immediately after `dotspacemacs/init', before layer
configuration.
It is mostly for variables that should be set before packages are loaded.
If you are unsure, try setting them in `dotspacemacs/user-config' first."

  ;; Let edge and corner drags follow the pointer between character boundaries.
  (when (featurep 'mac)
    (setq frame-resize-pixelwise t))

  ;; Consult made its source variables public and later removed the old
  ;; `consult--source-*' aliases.  Older Spacemacs compleseus layers still
  ;; use those private names, so provide cross-version aliases before package
  ;; configuration runs.  This can be removed once every machine's Spacemacs
  ;; includes upstream commit f445770f24cfff8622356dc5f90067145be98d79.
  (dolist (aliases '((consult--source-buffer . consult-source-buffer)
                     (consult--source-hidden-buffer . consult-source-hidden-buffer)
                     (consult--source-recent-file . consult-source-recent-file)
                     (consult--source-bookmark . consult-source-bookmark)
                     (consult--source-project-recent-file-hidden
                      . consult-source-project-recent-file-hidden)))
    (defvaralias (car aliases) (cdr aliases)))

  ;; Spacemacs commit 3bdd13cd2 (2026-08-23, spacemacs-editing) pushes onto
  ;; `evil-collection-binding-overrides' in dired-quick-sort's :config without
  ;; checking that evil-collection is installed.  It is not installed here, so
  ;; the variable is void and the first dired buffer of a session errors.
  ;; Declaring it makes that push harmless.
  (defvar evil-collection-binding-overrides nil)


  (setq org-babel-use-quick-and-dirty-noweb-expansion t)

  ;; Define required toggle variables
  (setq org-enable-transclusion-support t)
  (setq org-enable-bootstrap-support t)

  ;; (setq debug-on-error t)
  ;; A disconnected server client must not open the debugger and block
  ;; subsequent requests.  Match only this error, including its optional newline.
  (add-to-list 'debug-ignored-errors
               "\\`Process server <[0-9]+> not running: connection broken by remote peer\n?\\'")

  ;; Native compilation settings (only when Emacs has native-comp support)
  ;; macOS cask build currently disables native-comp for stability
  (when (boundp 'native-comp-eln-load-path)
    (add-to-list 'native-comp-eln-load-path "~/.cache/emacs/aot")
    (setq package-native-compile t)
    (setq native-comp-jit-compilation t
          native-comp-deferred-compilation t)
    ;; Silence native-comp warnings
    (setq native-comp-async-report-warnings-errors 'silent))

  ;; GC tuning (applies to all builds)
  (setq gc-cons-threshold (* 64 1024 1024)
        gc-cons-percentage 0.1)

  (setq dotspacemacs-elpa-quickstart t)

  ;; Silence byte-compiler warnings
  (setq byte-compile-warnings '(not obsolete))

  ;; Silence warnings during startup
  (setq warning-minimum-level :error)

  ;; Hybrid-mode (20250814) defines the old hybrid-mode-* names as obsolete
  ;; aliases, which leaves them permanently bound and makes the startup buffer
  ;; report bogus obsolete-variable warnings. Filter those aliases out so only
  ;; genuine misconfigurations surface.
  (defconst jay--ignored-obsolete-hybrid-vars
    '(hybrid-mode-default-state
      hybrid-mode-enable-hjkl-bindings
      hybrid-mode-enable-evilified-state
      hybrid-mode-use-evil-search-module)
    "Obsolete hybrid-mode variables that should not trigger startup warnings.")

  (defun jay--remove-ignored-obsolete (entries)
    "Return ENTRIES without any of `jay--ignored-obsolete-hybrid-vars'."
    (let (result)
      (dolist (entry entries (nreverse result))
        (unless (memq (car entry) jay--ignored-obsolete-hybrid-vars)
          (push entry result)))))

  (defun jay--filter-spacemacs-obsolete (orig-fn &rest args)
    "Call ORIG-FN after dropping hybrid-mode aliases from the check."
    (let ((spacemacs-obsolete-variable-list
           (jay--remove-ignored-obsolete spacemacs-obsolete-variable-list)))
      (apply orig-fn args)))

  (with-eval-after-load 'core-obsolete
    (advice-add 'spacemacs//check-obsolete-variables
                :around #'jay--filter-spacemacs-obsolete))

  ;; Teach the byte-compiler about newer declare keywords and hush obsolete CL aliases
  (load "byte-run" nil t)
  (load "macroexp" nil t)
  (require 'cl-macs)

  (defun jay/byte-run--set-important-return-value (fn _args value)
    (list 'function-put (list 'quote fn)
          ''important-return-value (list 'quote value)))

  (defun jay/register-important-return-value ()
    (dolist (table '(defun-declarations-alist macro-declarations-alist))
      (when (boundp table)
        (let* ((alist (symbol-value table))
               (entry (list 'important-return-value
                            #'jay/byte-run--set-important-return-value)))
          (set table (cons entry (assq-delete-all 'important-return-value alist)))))))

  (defun jay/clear-obsolete-cl-warnings ()
    (dolist (sym '(incf decf loop case function* destructuring-bind))
      (put sym 'byte-obsolete-info nil)))

  (jay/register-important-return-value)
  (jay/clear-obsolete-cl-warnings)

  (with-eval-after-load 'byte-run
    (jay/register-important-return-value))
  (with-eval-after-load 'cl-lib
    (jay/clear-obsolete-cl-warnings))
  (with-eval-after-load 'cl-macs
    (jay/clear-obsolete-cl-warnings))
  (with-eval-after-load 'cl
    (jay/clear-obsolete-cl-warnings))

  (defun jay/set-face-attribute-unspecified (orig face frame &rest args)
    (let ((plist args)
          (pairs '()))
      (while plist
        (let ((prop (pop plist))
              (val (pop plist)))
          (when (and (memq prop '(:foreground :background))
                     (or (null val)
                         (and (stringp val)
                              (string-match-p "^unspecified-" val))))
            (setq val 'unspecified))
          (push (cons prop val) pairs)))
      (apply orig face frame
             (cl-loop for (prop . val) in (nreverse pairs)
                      append (list prop val)))))

  (advice-add 'set-face-attribute :around #'jay/set-face-attribute-unspecified)


  ;; dotspacemacs/user-init  (or early in init.el)
  (setq package-quickstart nil            ; Emacs ≥27: load autoload cache
        dotspacemacs-check-for-update nil     ; Spacemacs: skip version ping
        dotspacemacs-enable-package-cleanup nil ; don't touch packages
        dotspacemacs-enable-package-quickstart nil)
  ;; --- tell Flyspell / Ispell to use Hunspell --------------------
  (setq-default ispell-program-name "/opt/homebrew/bin/hunspell"
                ispell-really-hunspell t
                ispell-dictionary      "en_US-large"
                ispell-personal-dictionary
                (expand-file-name "~/emacs/Spelling/personal.dic"))

  (setenv "DICPATH"   (expand-file-name "~/emacs/Spelling"))
  (setenv "DICTIONARY" "en_US-large")

  (require 'ispell)
  (defun jay/ispell-find-hunspell-dictionaries-in-scan-dir (original &rest args)
    "Run Hunspell discovery from a dedicated empty temporary directory."
    (let ((scan-dir (expand-file-name "jay-hunspell-scan"
                                      temporary-file-directory)))
      (make-directory scan-dir t)
      (let ((default-directory (file-name-as-directory scan-dir)))
        (apply original args))))
  (advice-add 'ispell-find-hunspell-dictionaries :around
              #'jay/ispell-find-hunspell-dictionaries-in-scan-dir)
  (dolist (mapping '(("en_US" "en_US-large")
                     ("american" "en_US-large")
                     ("english" "en_US-large")))
    (let ((name (car mapping)))
      (setq ispell-dicts-name2locale-equivs-alist
            (cons mapping
                  (assoc-delete-all name ispell-dicts-name2locale-equivs-alist)))))
  (dolist (entry '(("en_US" "[[:alpha:]]" "[^[:alpha:]]" "[']" nil ("-d" "en_US-large") nil utf-8)))
    (let ((name (car entry)))
      (setq ispell-local-dictionary-alist
            (cons entry (assoc-delete-all name ispell-local-dictionary-alist)))))

  )

(defun dotspacemacs/user-config ()
  "Configuration for user code:
This function is called at the very end of Spacemacs startup, after layer
configuration.
Put your configuration code here, except for variables that should be set
before packages are loaded."

;;; --- Load local packages ---------------------------------------------------
  ;; Load org-web-tools (web content to org-mode)
  ;; Package activation may have loaded the older ELPA build already.
  (let* ((dir (expand-file-name "~/emacs/emacs-settings/org-web-tools-master/"))
         (source (expand-file-name "org-web-tools.el" dir)))
    (setq load-path (cons dir (delete dir load-path)))
    (unless (and (fboundp 'org-web-tools--pandoc-option-probe)
                 (equal (symbol-file 'org-web-tools--html-to-org-with-pandoc) source))
      (load-file source)))

;;; --- macOS 15.5 deadlock workaround ----------------------------------------
  (when (eq system-type 'darwin)
    (setq process-adaptive-read-buffering nil
          process-connection-type nil))

;;; --- Org mode performance & stability --------------------------------------
  ;; Disable cache until deadlock is resolved
  (setq org-element-use-cache nil
        org-element-cache-persistent nil
        org-persist-disable-when-emacs-Q t
        org-fold-core-style 'text-properties
        org-agenda-inhibit-startup t
        org-startup-folded 'showeverything
        org-startup-indented nil)



;;; --- I/O & subprocesses ----------------------------------------------------
  ;; LSP: throttle file-watchers and increase pipe buffer
  (setq lsp-enable-file-watchers nil
        lsp-idle-delay 0.5
        read-process-output-max (* 2 1024 1024))

  ;; Disable file notifications for cloud storage to prevent sync errors
  (setq auto-revert-use-notify nil        ; Don't use file system events
        auto-revert-avoid-polling nil     ; Use polling instead
        auto-revert-interval 2)           ; Check every 2 seconds

  ;; Fix file-notify errors with Dropbox and other cloud storage
  (defun my/disable-file-notify-for-cloud-storage ()
    "Disable file notifications for files in cloud storage directories."
    (when (and buffer-file-name
               (or (string-match-p "Dropbox" buffer-file-name)
                   (string-match-p "iCloud" buffer-file-name)
                   (string-match-p "OneDrive" buffer-file-name)
                   (string-match-p "CloudStorage" buffer-file-name)))
      (setq-local auto-revert-use-notify nil)
      (setq-local buffer-stale-function
                  (lambda (&optional _noconfirm)
                    (not (verify-visited-file-modtime (current-buffer)))))))

  (add-hook 'find-file-hook #'my/disable-file-notify-for-cloud-storage)
  (add-hook 'after-revert-hook #'my/disable-file-notify-for-cloud-storage)

  ;; Suppress file-notify errors globally
  (defun jay/suppress-file-notify-errors (orig-fn &rest args)
    "Suppress errors from file-notify-add-watch."
    (condition-case nil
        (apply orig-fn args)
      (error nil)))
  (advice-add 'file-notify-add-watch :around #'jay/suppress-file-notify-errors)

  ;; Handle undo-fu-session issues with synced files
  (with-eval-after-load 'undo-fu-session
    (setq undo-fu-session-incompatible-files
          '("\\.gpg$" "/Dropbox/" "/CloudStorage/" "/iCloud/" "\\.org_archive$")))

  ;; Kill noisy language-server buffers silently when Emacs exits
  (add-hook 'lsp-after-initialize-hook
            (lambda ()
              (when (get-buffer-process (current-buffer))
                (set-process-query-on-exit-flag
                 (get-buffer-process (current-buffer)) nil))))

  ;; VC: drop Git polling (macOS bug in 29.x)
  (setq vc-handled-backends '(SVN Hg Bzr RCS CVS SCCS))

  ;; TRAMP: avoid ssh ControlMaster hangs on Sonoma/Sequoia
  (setq tramp-ssh-controlmaster-options "-o ControlPath=none"
        tramp-verbose 0)

  ;; Give Emacs 5 s to wait for process I/O, then move on
  (setq accept-process-output-timeout 5)

;;; --- Memory & GC -----------------------------------------------------------
  (setq gc-cons-threshold (* 64 1024 1024)
        gc-cons-percentage 0.1)

;;; --- Files & locks ---------------------------------------------------------
  (setq create-lockfiles nil
        auto-save-default t
        auto-save-interval 300)

;;; --- Emergency exit --------------------------------------------------------
  ;; Panic button: C-c C-! to save and exit
  (global-set-key (kbd "C-c C-!")
                  (lambda () (interactive)
                    (save-some-buffers t)
                    (kill-emacs)))



  ;; Define the minor mode so it's loaded on startup.
  (define-minor-mode org-config-files-local-mode
    "Minor mode for editing configuration files in Org mode."
    :init-value nil
    :lighter " OrgCfg"
    :keymap (let ((map (make-sparse-keymap)))
              (define-key map (kbd "<SPC>") 'insert-space)
              map)
    (message "org-config-files-local-mode is now %s" org-config-files-local-mode)
    (if org-config-files-local-mode
        (setq-local abbrev-mode nil)
        (kill-local-variable 'abbrev-mode)))


  ;; 1. ordinary “safe local variables”
  (add-to-list 'safe-local-variable-values '(lexical-binding . t))
  (put 'org-config-files-local-mode 'safe-local-variable #'booleanp)
  (put 'enable-local-eval        'safe-local-variable #'booleanp)

  ;; 2. eval forms you’re willing to trust (Emacs 29+; see note below)
  (when (boundp 'safe-local-eval-forms)
    (add-to-list 'safe-local-eval-forms
                 '(org-config-files-local-mode 1)))

  (load "/Users/jay/emacs/emacs-settings/spacemacs-new-config.el")
  (load "/Users/jay/gnulisp/smart-return.el")
  (load "/Users/jay/emacs/emacs-settings/keybinding-docs" t)
  (load "/Users/jay/emacs/local-config.el")
  ;;  (load "/Users/jay/emacs/emacs-settings/aibo-config.el")
  ;; (load "/Users/jay/emacs/emacs-settings/aibo-power-pack.el")


  ;; Define a list of additional paths
  (defvar my-additional-paths
    '("/usr/local/bin"
      "/opt/homebrew/bin"
      "/Applications/Firefox.app/Contents/MacOS"))

  ;; Merge PATH additions while filtering out unwanted toolchains
  (let* ((windsurf-pattern "/\\.codeium/windsurf")
         (path-sep (if (boundp 'path-separator) path-separator ":"))
         (env-paths (split-string (or (getenv "PATH") "") path-sep t))
         (merged-paths
          (let (collected)
            (dolist (dir (append env-paths my-additional-paths) (nreverse collected))
              (unless (or (member dir collected)
                          (string-match-p windsurf-pattern dir))
                (push dir collected))))))
    (setenv "PATH" (mapconcat #'identity merged-paths path-sep))
    (setq exec-path
          (let (collected)
            (dolist (dir (append merged-paths exec-path) (nreverse collected))
              (unless (or (member dir collected)
                          (string-match-p windsurf-pattern dir))
                (push dir collected))))))


  ;; Rest of your configuration
  (message "Final PATH: %s" (getenv "PATH"))



  )


;; Do not write anything past this comment. This is where Emacs will
;; auto-generate custom variable definitions.


(defun dotspacemacs/emacs-custom-settings ()
  "Emacs custom settings.
This is an auto-generated function, do not modify its content directly, use
Emacs customize menu instead.
This function is called at the very end of Spacemacs initialization."
  (custom-set-variables
   ;; custom-set-variables was added by Custom.
   ;; If you edit it by hand, you could mess it up, so be careful.
   ;; Your init file should contain only one such instance.
   ;; If there is more than one, they won't work right.
   '(calendar-week-start-day 1)
   '(counsel-search-engine 'google)
   '(deft-directory
     "/Users/jay/Library/Mobile Documents/27N4MQEA55~pro~writer/Documents/" t)
   '(dired-preview-delay 0.2)
   '(evil-want-Y-yank-to-eol nil)
   '(eww-search-prefix "https://www.google.com/search?q=jay+dixit/?q=")
   '(flycheck-disabled-checkers '(proselint))
   '(goto-address-mail-face 'org-link)
   '(jay/notch-display-identifiers '("DELL U3223QE" "Built-in" "Retina Display"))
   '(jinx-include-modes '(text-mode prog-mode conf-mode org-mode))
   '(line-number-mode t)
   '(marginalia-align 'left nil nil "Customized with use-package marginalia")
   '(mode-line-compact 'long)
   '(org-attach-expert nil)
   '(org-attach-id-dir "/Users/jay/Dropbox/roam/attachments")
   '(org-ellipsis " 🪜 ")
   '(org-export-preserve-breaks nil)
   '(org-html-prefer-user-labels t)
   '(org-list-demote-modify-bullet nil)
   '(org-noter-auto-save-last-location t)
   '(org-noter-insert-note-no-questions t)
   '(org-safe-remote-resources
     '("\\`https://photos1\\.blogger\\.com\\(?:/\\|\\'\\)" "\\`https://blogger\\.googleusercontent\\.com\\(?:/\\|\\'\\)" "\\`https://fniessen\\.github\\.io/org-html-themes/org/theme-bigblow\\.setup\\'"))
   '(org-sidebar-jump-indirect t)
   '(org-sidebar-tree-jump-fn 'org-sidebar-tree-jump-source)
   '(org-superstar-headline-bullets-list '(42 42 42 42))
   '(org-superstar-item-bullet-alist '((42 . 183) (43 . 183) (45 . 183)))
   '(org-superstar-remove-leading-stars t)
   '(org-tempo-keywords-alist
     '(("l " . "src emacs-lisp ")
       ("H" . "html")
       ("A" . "ascii")
       ("i" . "index")))
   '(org-transclusion-exclude-elements '(property-drawer))
   '(org-transclusion-extensions
     '(org-transclusion-src-lines org-transclusion-font-lock org-transclusion-indent-mode))
   '(org-transclusion-include-first-section nil)
   '(org-twbs-head-include-default-style nil)
   '(org-twbs-head-include-scripts nil)
   '(org-twbs-htmlize-output-type 'css)
   '(package-selected-packages
     '(emacsql-sqlite s mw-thesaurus org-bookmark-heading org-mac-link org-pomodoro org-sticky-header ox-clip ox-tufte palimpsest paredit point-stack quelpa-use-package rainbow-mode re-builder recentf regex-tool rspec-mode sudo-edit titlecase unfill visible-mark wc-mode wrap-region xah-replace-pairs))
   '(package-vc-selected-packages
     '((lisp-fsrs :vc-backend Git :url "https://github.com/open-spaced-repetition/lisp-fsrs")
       (org-mindmap :vc-backend Git :url "https://github.com/krvkir/org-mindmap.git")
       (org-srs :vc-backend Git :url "https://github.com/bohonghuang/org-srs")))
   '(paradox-github-token t)
   '(sp-escape-wrapped-region nil)
   '(tab-bar-close-button-show nil)
   '(tab-bar-new-button-show nil)
   '(warning-suppress-log-types '((use-package)))
   '(wc-modeline-format "[Words: %tw Chars: %tc"))
  (custom-set-faces
   ;; custom-set-faces was added by Custom.
   ;; If you edit it by hand, you could mess it up, so be careful.
   ;; Your init file should contain only one such instance.
   ;; If there is more than one, they won't work right.
   '(beacon ((t (:inherit highlight))))
   '(bold ((t (:inherit font-lock-warning-face :weight bold))))
   '(flyspell-duplicate ((t (:underline (:style wave :color "red")))))
   '(flyspell-incorrect ((t (:underline (:style wave :color "red")))))
   '(font-lock-comment-face ((t (:foreground "red"))))
   '(italic ((t (:foreground "DarkViolet" :slant italic :height 1.2 :family "Garamond"))))
   '(marginalia-documentation ((t (:inherit marginalia-key :foreground "dark red"))))
   '(org-code ((t (:foreground "#a0222b" :background "#f6f8fa" :family "Monaco" :height 0.85))))
   '(org-done ((t (:background "light green"))))
   '(org-drill-visible-cloze-face ((t (:background "#FFFFD7" :foreground "black"))))
   '(org-ellipsis ((t (:family "Iosevka Nerd Font" :foreground "LightGray" :underline nil))))
   '(org-headline-done ((t (:strike-through t))))
   '(org-level-6 ((t (:extend nil :foreground "#0077CC" :slant normal :weight bold :height 1.0))))
   '(org-link ((t (:inherit link :underline nil))))
   '(org-list-dt ((t (:box nil :weight bold :height 1.4))))
   '(org-quote ((t (:inherit default :background "#f5f7ff" :foreground "Charcoal" :slant normal :height 0.8 :family "Consolas"))))
   '(org-roam-title ((t (:foreground "darkgreen" :underline t :weight bold))))
   '(org-transclusion ((t (:extend t :background "white smoke" :foreground "black"))))
   '(org-transclusion-fringe ((t (:background "yellow" :foreground "yellow"))))
   '(org-transclusion-source ((t nil)))
   '(org-transclusion-source-edit ((t (:background "#fff3da"))))
   '(org-transclusion-source-fringe ((t nil)))
   '(tab-bar ((t (:inherit (default variable-pitch) :background "black" :foreground "black" :height 2.0))))
   '(tab-bar-tab ((t (:inherit tab-bar :box 1))))
   '(tab-bar-tab-group-inactive ((t (:inherit (shadow tab-bar-tab-inactive) :foreground "black"))))
   '(variable-pitch ((t (:family "\"Courier\" "))))
   '(zz-fringe-for-narrowing ((t (:background "#darkgrey")))))
  )
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(evil-want-Y-yank-to-eol nil)
 '(flycheck-disabled-checkers '(proselint))
 ;; '(org-agenda-files '("/Users/jay/Dropbox/roam/notes/accountability.org"))
 '(org-export-preserve-breaks nil)
 '(org-noter-auto-save-last-location t)
 '(org-noter-insert-note-no-questions t)
 '(org-sidebar-jump-indirect t)
 '(org-sidebar-tree-jump-fn 'org-sidebar-tree-jump-source)
 '(package-selected-packages
   '(
     emacsql-sqlite
     s
     mw-thesaurus
     org-bookmark-heading
     ;; org-download
     ;; org-drill
     ;;         org-fstree
     org-mac-link
     ;; org-mime
     org-pomodoro
     ;; org-roam
     ;;                   org-roam-ui
     org-sticky-header
     ox-clip
     ;; ox-epub
     ;; ox-gfm
     ;; org-noter
     ;; org-noter-pdftools
     ;; org-pdftools
     ;; org-sidebar
     ;; ox-twbs
     ox-tufte
     palimpsest
     paredit
     ;; peg
     ;; plain-org-wiki
     point-stack
     ;; polymode
     ;; popup
     ;; project-explorer
     quelpa-use-package
     rainbow-mode
     re-builder
     recentf
     regex-tool
     rspec-mode
     ;;                 scratch
     ;;               scratch-message
     ;;             stripe-buffer
     sudo-edit
     ;; tabbar
     ;;           tiny
     titlecase
     ;; tldr
     ;; transcribe
     unfill
     visible-mark
     wc-mode
     web-mode
     wrap-region
     ;; writeroom-mode
     xah-replace-pairs
     )
   ))
