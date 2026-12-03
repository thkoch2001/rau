;;; rau-be.el --- Backend for Rau Window Manager -*- lexical-binding: t -*-

;; Copyright (C) 2026 Thomas Koch

;;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Backend part of Rau, see rau.el for more information.

;;; Code:

(require 'cl-lib)
(require 'ewc)
(require 'map)          ; needed for `map' pcase pattern
(require 'pcase)
(require 'rau-lib)
(require 'seq)
(require 'subr-x)

(declare-function rau--task-assign-emacs-frame "rau" (output-id))
(declare-function rau--task-consume-key-event "rau" (event needs-focus))
(declare-function rau--task-delete-frame "rau" (frame-id output-id))
(declare-function rau--task-kill-buffer "rau" (window-id))
(declare-function rau--task-link-emacs-frame-to-window "rau" (title window-id))
(declare-function rau--task-rename-buffer "rau" (window-id name))
(declare-function rau--task-select-window "rau" (window-id))
(declare-function rau--task-set-frame-position "rau" (frame-id position))
(declare-function rau--task-setup-new-external-window "rau" (window-id title))
(declare-function rau--tasks-enqueue "rau" (fn &rest args))
(declare-function rau--update-focus-request "rau" (&rest args))

;;; Configuration and state

(defvar rau--state nil
  "Current global rau WM state.")

(defcustom rau-pointer-bindings-modifiers '(super)
  "Modifiers for pointer bindings."
  :type `(set ,@(mapcar (lambda (cons) `(const ,(car cons)))
                        rau--modifier-bits))
  :group 'rau)

;;; State structs

(cl-defstruct (rau--output (:constructor rau--output-make))
  "State for a River output."
  (dimensions '(0 . 0))
  ;; emacs frame-id
  (frame-id nil)
  (fullscreen-window-wl nil :type (or null ewc-object))
  (ls-output-wl nil :type ewc-object)
  (position '(0 . 0)))

(cl-defstruct (rau--ls-output (:constructor rau--ls-output-make))
  "State for a River output."
  (output-wl nil :type ewc-object)
  (non-excl-position '(0 . 0))
  (non-excl-dimensions '(0 . 0)))

(defconst rau--tag-outputframe :rau--frame
  "Tag for `river-window-v1' objects that are Emacs frames.")

(defconst rau--tag-external :rau--external
  "Tag for `river-window-v1' objects that are external windows.")

(defconst rau--tag-floating :rau--floating
  "Tag for `river-window-v1' objects that are floating.")

(defconst rau--tag-new-external :rau--new-external-window
  "Tag for `river-window-v1' objects that are not yet categorized.")

(defconst rau--tag-tiled :rau--tiled
  "Tag for `river-window-v1' objects that are not floating but tiled.")

(cl-defstruct (rau--window (:constructor rau--window-make))
  "State for a River window."
  absolute-position
  actual-dimensions
  app-id
  dimensions
  dimensions-hint-max
  dimensions-hint-min
  ;; emacs frame-id, either the own for emacs output frame or of the
  ;; containing frame for tiled external window
  frame-id
  (node-wl nil :type ewc-object)
  parent-wl
  pid
  ;; position=nil means the window is hidden
  position
  title)

(cl-defstruct (rau--seat (:constructor rau--seat-make))
  "State for a River seat."
  delta
  ;; id of ewc-object for which the last focus request was sent
  ;; This could be a focus_window or a focus_shell_surface request
  (focus-last-id -1)

  ;; nil or either an id or t for focus-last-id
  focus-requested
  (ls-seat-wl nil :type ewc-object)
  on-op-delta
  on-op-end
  op-window-wl
  pointer-in-window-id)

(cl-defstruct (rau--binding (:constructor rau--binding-make))
  "State for one global XKB binding."
  allow-when-locked
  event
  key
  keysym
  layout
  modifiers
  needs-focus
  seat-wl)

;; see linux include/uapi/linux/input-event-codes.h
;; used to bind pointer-bindings
(defconst rau--btn-left #x110)
(defconst rau--btn-right #x111)
(defconst rau--btn-middle #x112)

(cl-defstruct (rau--pointer-binding (:constructor rau--pointer-binding-make))
  "State for one pointer binding."
  (seat-wl nil :type ewc-object)
  on-pressed
  on-released)

(cl-defstruct (rau--state (:constructor rau--state-make))
  "Holds the state of the rau Wayland client."
  (client nil :type ewc-client)
  default-output-id
  session-locked

  ;; least recently created floating window
  ;; might point to a deleted window!
  last-floating-window-id

  manage-dirty-timer
  ;; manage queue: list of (ewc-object 'request args) for the next manage
  ;; cycle
  manage-queue
  render-queue)

(ewc-define-data-accessors rau--output)
(ewc-define-data-accessors rau--ls-output)
(ewc-define-data-accessors rau--window)
(ewc-define-data-accessors rau--seat)
(ewc-define-data-accessors rau--binding)
(ewc-define-data-accessors rau--pointer-binding)

;;; Data access helpers

(defun rau--outframe-wl-output-wl (frame-wl)
  "Find OUTPUT-WL for FRAME-WL via `frame-id'."
  (when-let* ((frame-id (rau--window-wl-frame-id frame-wl))
              (client (rau--state-client rau--state)))
    (cl-find frame-id
             (ewc-objects client 'river-output-v1)
             :key #'rau--output-wl-frame-id)))

(defun rau--frame-wl-for-extwin-wl (window-wl)
  "Find outputframe window-wl displaying external WINDOW-WL via `frame-id'."
  (when-let* ((client (rau--state-client rau--state))
              (outputframes (ewc-objects client rau--tag-outputframe))
              (frame-id (rau--window-wl-frame-id window-wl)))
    (cl-loop for frame-wl in outputframes
             if (eq frame-id (rau--window-wl-frame-id frame-wl))
             return frame-wl)))

(defun rau--dimensions-for-outputframe (output-wl)
  "Get dimensions from OUTPUT-WL or its ls-output-wl non-exclusive-area."
  (if-let* ((ls-output-wl (rau--output-wl-ls-output-wl output-wl))
            (non-excl-dimensions (rau--ls-output-wl-non-excl-dimensions ls-output-wl))
            ((not (equal '(0 . 0) non-excl-dimensions))))
      non-excl-dimensions
    (rau--output-wl-dimensions output-wl)))

(defun rau--position-for-outputframe (output-wl)
  "Get position from OUTPUT-WL or its ls-output-wl non-exclusive-area."
  (if-let* ((ls-output-wl (rau--output-wl-ls-output-wl output-wl))
            (non-excl-position (rau--ls-output-wl-non-excl-position ls-output-wl))
            ((not (equal '(0 . 0) non-excl-position))))
      non-excl-position
    (rau--output-wl-position output-wl)))


;;; Protocol loading

(eval-and-compile
  (defconst rau--protocol-basenames
    '(("wayland" wl-display wl-registry)
      "river-window-management-v1"
      "river-xkb-bindings-v1"
      "river-layer-shell-v1")
    "Wayland protocols used by rau.")

  (defun rau--protocol-dir ()
    "Return the protocol directory next to the rau.el source.
The location is resolved relative to rau.el itself, not the file that
happens to be loading, so `rau--read-protocols' expands correctly even
when used from other files (e.g. tests)."
    (let* ((rau-file
            (cond
             ;; rau-be.el is currently being loaded.
             ((and load-file-name
                   (member (file-name-nondirectory load-file-name)
                           '("rau-be.el" "rau-be.elc")))
              load-file-name)
             ;; rau-be.el is currently being byte-compiled.
             ((and (bound-and-true-p byte-compile-current-file)
                   (member (file-name-nondirectory byte-compile-current-file)
                           '("rau-be.el" "rau-be.elc")))
              byte-compile-current-file)
             ;; Expansion originates from some other file: find rau-be.el
             ;; on the load path.
             (t
              (or (locate-file "rau-be" load-path '(".el" ".elc"))
                  (error "Rau: cannot locate rau-be.el; add its directory to `load-path'")))))
           (rau-dir (file-name-directory (expand-file-name rau-file))))
      (expand-file-name "protocol" rau-dir)))

  (defun rau--protocol-file (basename)
    "Return the absolute XML file path for protocol BASENAME."
    (expand-file-name (concat basename ".xml")
                      (rau--protocol-dir)))

  (defmacro rau--read-protocols ()
  "Expand to an `ewc-read' form with protocol paths and interface filters."
  `(ewc-read
    ,@(mapcar
       (lambda (spec)
         (let ((spec (ensure-list spec)))
           (cons (rau--protocol-file (car spec))
                 (cdr spec))))
       rau--protocol-basenames))))

(defconst rau--global-binds
  '("river_window_manager_v1"
    "river_xkb_bindings_v1"
    "river_layer_shell_v1")
  "Wayland globals that rau binds.")

(defconst rau--edges-all 15
  "River Edges::all() bitmask.")

;;; Basic helpers

(defun rau--make-buffer-name (app-id title)
  "Return a buffer name string using APP-ID and TITLE."
  (let ((title-trunc (if (> (length title) 40)
                         (format "%s…" (substring title 0 40))
                       title)))
    (if app-id
        (concat title-trunc " - " app-id)
      title-trunc)))

(cl-defmacro rau--do (tag obj state &body body)
  "Iterate over ewc objects in STATE with TAG, set OBJ to current item.
TAG is a form that evaluates to or is an ewc-object tag, for example
`rau--tag-external', `rau--tag-outputframe', or `'river-output-v1'.

STATE is evaluated once and bound to that same name within BODY."
  (declare (indent 1))
  (unless (symbolp state)
    (error "rau--do: STATE slot must be a symbol, got: %S" state))
  `(let ((,state ,state))
     (dolist (,obj (ewc-objects (rau--state-client ,state) ,tag))
       ,@body)))

(defun rau--remove (object-wl)
  "Remove OBJECT-WL from ewc objects table.
See also `rau-on-wl-display-delete-id'."
  (ewc-object-remove (rau--state-client rau--state) object-wl))

(defun rau--destroy (object-id)
  "Send destroy request for OBJECT-ID and remove object from ewc client."
  (when-let* ((client (rau--state-client rau--state))
              (object-wl (ewc-object-get client object-id)))
    (rau--remove object-wl)
    (rau--request object-wl 'destroy)))

(defun rau--request (object-wl request &optional arguments)
  "Send REQUEST on OBJECT-WL (or id) using the current rau Wayland client."
  (let* ((client (rau--state-client rau--state))
         (o
          (if (ewc-object-p object-wl)
              object-wl
            (ewc-object-get client object-wl))))
    (ewc-request client o request arguments)))

;;; Manage cycle preparation

(defun rau--mark-manage-dirty ()
  "Mark that a new manage sequence is needed."
  (unless (rau--state-manage-dirty-timer rau--state)
    (setf (rau--state-manage-dirty-timer rau--state)
          (run-at-time
           0 nil
           (lambda ()
             (setf (rau--state-manage-dirty-timer rau--state) nil)
             (when-let* ((client (rau--state-client rau--state))
                         (wm-wl (ewc-object-first client 'river-window-manager-v1)))
               (rau--request wm-wl 'manage-dirty)))))))

(defun rau--manage-enqueue (ewc-object request &optional args)
  "Enqueue REQUEST on EWC-OBJECT (or id) with ARGS for next manage cycle."
  (push `(,ewc-object ,request ,args) (rau--state-manage-queue rau--state))
  (rau--mark-manage-dirty))

(defun rau--render-enqueue (ewc-object request &optional args)
  "Enqueue REQUEST on EWC-OBJECT (or id) with ARGS for next render cycle."
  (push `(,ewc-object ,request ,args) (rau--state-render-queue rau--state)))

;;; Focus

(defun rau--get-focus-target-wl (seat-wl)
  "Return Wayland window that should be focused on SEAT-WL."
  (unwind-protect
      (when-let* ((requested (rau--seat-wl-focus-requested seat-wl))
                  (requested-id (if (equal requested t)
                                    (rau--seat-wl-focus-last-id seat-wl)
                                  requested))
                  ((not (equal -1 requested-id)))
                  (client (rau--state-client rau--state)))
        (if-let* ((target-wl (ewc-object-get client requested-id)))
            target-wl
          (rau--fe #'rau--tasks-enqueue #'rau--update-focus-request)
          (lgr-warn rau--lgr "focus target gone: requested=%S" requested)
          (throw 'focus-target-gone nil)))
    (setf (rau--seat-wl-focus-requested seat-wl) nil)))

(defun rau--reconcile-focus (seat-wl)
  "Set focus for SEAT-WL as rau--seat-wl-focus-requested."
  (catch 'focus-target-gone
    (when-let* ((target-wl (rau--get-focus-target-wl seat-wl))
                (target-id (ewc-object-id target-wl)))
      (lgr-debug rau--lgr "reconcile focus-window id=%d title=%s"
                 target-id
                 (rau--window-wl-title target-wl))

      (rau--request seat-wl 'focus-window `((window . ,target-id)))
      (setf (rau--seat-wl-focus-last-id seat-wl) target-id)

      (when-let* ((frame-wl (if (ewc-object-tagged-p target-wl rau--tag-external)
                                (rau--frame-wl-for-extwin-wl target-wl)
                              target-wl))
                  (output-wl (rau--outframe-wl-output-wl frame-wl))
                  (ls-output-wl (rau--output-wl-ls-output-wl output-wl)))
        (rau--request ls-output-wl 'set-default)
        (setf (rau--state-default-output-id rau--state) (ewc-object-id output-wl)))

      (when-let* (((ewc-object-tagged-p target-wl rau--tag-external)))
        (rau--fe #'rau--tasks-enqueue #'rau--task-select-window target-id)))))

(defun rau--focus-last-floating ()
  (when-let* ((id (rau--state-last-floating-window-id rau--state))
              (client (rau--state-client rau--state))
              (window-wl (ewc-object-get client id)))
    (rau--request-focus id)))

(defun rau--request-focus (target)
  (rau--request-focus-for-seat
   (ewc-object-first (rau--state-client rau--state) 'river-seat-v1)
   target))

(defun rau--request-focus-for-seat (seat-wl target)
  "Request focus on SEAT-WL to TARGET.
TARGET is either an ewc-object, an object id or t for last focused."
  (when-let* ((id (if (ewc-object-p target) (ewc-object-id target) target)))
    (setf (rau--seat-wl-focus-requested seat-wl) id)
    (rau--mark-manage-dirty)))

;;; Keybindings

(defun rau--make-bindings (seat-wl parsed-keys)
  "Make `rau--binding' structs for PARSED-KEYS on SEAT-WL."
  (mapcar (lambda (k)
            (apply #'rau--binding-make :seat-wl seat-wl k))
          parsed-keys))

(defun rau--bind-parsed-keys (parsed-keys)
  (rau--bind-parsed-keys-for-seat
   (ewc-object-first (rau--state-client rau--state) 'river-seat-v1)
   parsed-keys))

(defun rau--bind-parsed-keys-for-seat (seat-wl parsed-keys)
  "Actually bind PARSED-KEYS on SEAT-WL.
See `rau-bind-keys' in the frontend for the public function."
  (when-let* ((client (rau--state-client rau--state))
              (xkb-bindings-wl (ewc-object-first client 'river-xkb-bindings-v1))
              (seat-id (ewc-object-id seat-wl)))
    (let ((bindings (rau--make-bindings seat-wl parsed-keys))
          (existing-bindings (seq-filter
                              (lambda (b) (eq seat-wl (rau--binding-seat-wl b)))
                              (mapcar #'ewc-object-data
                                      (ewc-objects client 'river-xkb-binding-v1)))))
      (dolist (binding bindings)
        (dolist (existing existing-bindings)
          (when (or (equal (rau--binding-key binding)
                           (rau--binding-key existing))
                    (and
                     (equal (rau--binding-keysym binding)
                            (rau--binding-keysym existing))
                     (equal (rau--binding-modifiers binding)
                            (rau--binding-modifiers existing))))
            (error "Key binding %s already exists: %s"
                   (rau--binding-key binding)
                   (rau--binding-key existing))))
        (let ((binding-wl (ewc-object-add client 'river-xkb-binding-v1)))
          (setf (ewc-object-data binding-wl) binding)
          (rau--request xkb-bindings-wl 'get-xkb-binding
                        `((seat . ,seat-id)
                          (keysym . ,(rau--binding-keysym binding))
                          (modifiers . ,(rau--binding-modifiers binding))
                          (id . ,(ewc-object-id binding-wl))))
          (when-let* ((layout (rau--binding-layout binding)))
            (rau--manage-enqueue
             binding-wl
             'set-layout-override
             `((layout . ,layout))))
          (rau--manage-enqueue
           binding-wl
           'enable))))))


;;; Fullscreen toggle

(defun rau--fullscreen-exit (window-wl output-wl)
  "Exit fullscreen for WINDOW-WL on OUTPUT-WL.
Also resets the fullscreen-window-wl slot of OUTPUT-WL to nil.  When
switching fullscreen between windows, call this before
`rau--fullscreen-enter'."
  (lgr-debug rau--lgr "fs exit window-id=%d output-id=%d"
             (ewc-object-id window-wl)
             (ewc-object-id output-wl))
  (rau--manage-enqueue window-wl 'inform-not-fullscreen)
  (rau--manage-enqueue window-wl 'exit-fullscreen)
  (when-let* ((dimensions (rau--window-wl-dimensions window-wl)))
    (rau--manage-enqueue window-wl 'propose-dimensions
                         (rau--cons-as dimensions 'width 'height)))
  (setf (rau--output-wl-fullscreen-window-wl output-wl) nil))

(defun rau--fullscreen-enter (window-wl output-wl)
  "Enter fullscreen for WINDOW-WL on OUTPUT-WL."
  (lgr-debug rau--lgr "fs enter window-id=%d output-id=%d"
             (ewc-object-id window-wl)
             (ewc-object-id output-wl))
  (rau--manage-enqueue window-wl 'inform-fullscreen)
  (rau--manage-enqueue window-wl 'fullscreen
                       `((output . ,(ewc-object-id output-wl))))
  (setf (rau--output-wl-fullscreen-window-wl output-wl) window-wl))

(defun rau--toggle-fullscreen-by-window-id (window-id)
  "Toggle fullscreen for WINDOW-ID."
  (lgr-debug rau--lgr "Toggle fs window-id=%S" window-id)
  (if-let* ((window-wl (ewc-object-get (rau--state-client rau--state) window-id))
            (frame-wl (rau--frame-wl-for-extwin-wl window-wl))
            (output-wl (rau--outframe-wl-output-wl frame-wl)))
      (let ((current-fs (rau--output-wl-fullscreen-window-wl output-wl)))
        (if current-fs
            (rau--fullscreen-exit current-fs output-wl)
          (rau--fullscreen-enter window-wl output-wl)))
    (lgr-error rau--lgr "toggle-fs: boundp window-wl=%S, frame-wl=%S, output-wl=%S"
               (boundp window-wl) (boundp frame-wl) (boundp output-wl))))

;;; Floating windows

;;;; Move floating window

(defun rau--floating-on-move-start (window-wl seat-wl)
  "Start a move pointer operation for floating WINDOW-WL on SEAT-WL."
  (when (ewc-object-tagged-p window-wl rau--tag-floating)
    (setf (rau--seat-wl-on-op-delta seat-wl) #'rau--floating-on-op-delta-move
          (rau--seat-wl-on-op-end seat-wl) #'rau--floating-on-move-end)
    (rau--manage-enqueue seat-wl 'op-start-pointer)))

(defun rau--floating-on-op-delta-move (window-wl delta)
  "Update the move pointer operation for floating WINDOW-WL to DELTA."
  (let* ((node-wl (rau--window-wl-node-wl window-wl))
         ;; TODO absolute-position is unknown for windows that existed before rau started
         ;; probably due to default-output being nil
         (position (rau--window-wl-absolute-position window-wl))
         (new-position (rau--apply-cons #'+ position delta)))
    (rau--render-enqueue node-wl 'set-position (rau--cons-as new-position 'x 'y))))

(defun rau--floating-on-move-end (window-wl seat-wl delta)
  "Finish the move pointer operation for floating WINDOW-WL on SEAT-WL with DELTA."
  (let* ((position (rau--window-wl-absolute-position window-wl)))
    (setf (rau--window-wl-absolute-position window-wl) (rau--apply-cons #'+ position delta))
    (rau--manage-enqueue seat-wl 'op-end)))

(defun rau--floating-on-resize-start (window-wl seat-wl)
  "Start a resize pointer operation for floating WINDOW-WL on SEAT-WL."
  (when (ewc-object-tagged-p window-wl rau--tag-floating)
    (setf (rau--seat-wl-on-op-delta seat-wl) #'rau--floating-on-op-delta-resize
          (rau--seat-wl-on-op-end seat-wl) #'rau--floating-on-resize-end
          (rau--window-wl-dimensions window-wl) (rau--window-wl-actual-dimensions window-wl))
    (rau--manage-enqueue seat-wl 'op-start-pointer)))

(defun rau--floating-on-op-delta-resize (window-wl delta)
  "Update the resize pointer operation for floating WINDOW-WL to DELTA."
  (let* ((dimensions (rau--window-wl-dimensions window-wl))
         (new-dimensions (rau--apply-cons #'+ dimensions delta)))
    (rau--manage-enqueue window-wl 'propose-dimensions (rau--cons-as new-dimensions 'width 'height))))

(defun rau--floating-on-resize-end (window-wl seat-wl delta)
  "Finish resize pointer operation for floating WINDOW-WL on SEAT-WL with DELTA."
  (let* ((dimensions (rau--window-wl-dimensions window-wl)))
    (setf (rau--window-wl-dimensions window-wl) (rau--apply-cons #'+ dimensions delta))
    (rau--manage-enqueue seat-wl 'op-end)))

;;; Layer shell attachment helpers

(defun rau--ensure-ls-output (output-wl)
  "Create a layer-shell output object for OUTPUT-WL if possible."
  (when-let* (((null (rau--output-wl-ls-output-wl output-wl)))
              (client (rau--state-client rau--state))
              (ls-wl (ewc-object-first client 'river-layer-shell-v1))
              (ls-output-wl
               (ewc-object-add client 'river-layer-shell-output-v1)))
    (setf (rau--output-wl-ls-output-wl output-wl) ls-output-wl
          (ewc-object-data ls-output-wl) (rau--ls-output-make :output-wl output-wl))
    (rau--request ls-wl 'get-output
                  `((id . ,(ewc-object-id ls-output-wl))
                    (output . ,(ewc-object-id output-wl))))))

(defun rau--init-pointer-binding (seat-wl modifiers button data)
  "Init pointer binding for SEAT-WL.
See `rau--modifiers-bitmap' for MODIFIERS.  See rau--btn- constants for
BUTTON.  See `rau--pointer-binding' for DATA."
  (let* ((client (rau--state-client rau--state))
         (pb-wl (ewc-object-add client 'river-pointer-binding-v1)))
    (setf (ewc-object-data pb-wl)
          (apply #'rau--pointer-binding-make :seat-wl seat-wl data))
    (rau--request seat-wl 'get-pointer-binding
                  `((id . ,(ewc-object-id pb-wl))
                    (button . ,button)
                    (modifiers . ,(rau--modifiers-bitmap modifiers))))
    (rau--manage-enqueue pb-wl 'enable)))

(defun rau--ensure-ls-seat (seat-wl)
  "Create a layer-shell seat object for the SEAT-WL."
  (when-let* (((null (rau--seat-wl-ls-seat-wl seat-wl)))
              (client (rau--state-client rau--state))
              (ls-wl (ewc-object-first client 'river-layer-shell-v1))
              (ls-seat-wl
               (ewc-object-add client 'river-layer-shell-seat-v1)))
    (setf (ewc-object-data ls-seat-wl) seat-wl
          (rau--seat-wl-ls-seat-wl seat-wl) ls-seat-wl)
    (rau--request ls-wl 'get-seat
                   `((id . ,(ewc-object-id ls-seat-wl))
                     (seat . ,(ewc-object-id seat-wl))))
    (rau--init-pointer-binding seat-wl
                               rau-pointer-bindings-modifiers
                               rau--btn-left
                               '(:on-pressed rau--floating-on-move-start))
    (rau--init-pointer-binding seat-wl
                               rau-pointer-bindings-modifiers
                               rau--btn-middle
                               '(:on-pressed
                                 (lambda (window-wl _seat-wl)
                                   (when (ewc-object-tagged-p window-wl rau--tag-external)
                                     (rau--manage-enqueue window-wl 'close)))))
    (rau--init-pointer-binding seat-wl
                               rau-pointer-bindings-modifiers
                               rau--btn-right
                               '(:on-pressed rau--floating-on-resize-start))))

;;; Listeners

;; Order event listeners by their order in the protocol definitions!

;;;; wayland protocol
;;;; wl-display listeners
(defun rau--on-wl-display-error (_display-wl args)
  (pcase-let (((map object-id code message) args))
    (lgr-error rau--lgr "wl_display error: object-id=%d code=%d message=%s"
               object-id
               code
               (ewc-to-utf8 message))
    (when-let* ((client (rau--state-client rau--state))
                (object (ewc-object-get client object-id)))
      (lgr-error rau--lgr "object id=%d interface=%s tags=%S"
                 object-id
                 (ewc-object-interface object)
                 (ewc-object-tags object)))))

(defun rau--on-wl-display-delete-id (_display-wl args)
  "Server acknowledges deletion of object created by client.
Note that server does not send this event for objects created by
server (e.g. window, output).  Thus object removal must be done at the
point where also the destroy request is sent."
  (pcase-let (((map id) args)
              (client (rau--state-client rau--state)))
    (ewc-object-remove-id client id)))

;;;; wl-registry listeners
(defun rau--on-wl-registry-global (registry-wl args)
  (pcase-let (((map name interface version) args))
    (when-let* ((ifsym (intern (string-replace "_" "-" interface)))
                (client (rau--state-client rau--state))
                ((member interface rau--global-binds))
                (xml-version (ewc-interface-version client ifsym))
                (bind-version
                 (if xml-version (min version xml-version) version))
                (global (ewc-object-add client ifsym)))

      (lgr-debug rau--lgr "rau: binding global %s version %s" interface bind-version)
      (rau--request registry-wl 'bind
                     `((name . ,name)
                       (interface-len . ,(1+ (string-bytes interface)))
                       (interface . ,interface)
                       (version . ,bind-version)
                       (id . ,(ewc-object-id global))))
      (pcase ifsym
        ('river-layer-shell-v1
         ;; Attach layer-shell objects to existing outputs/seats in STATE."
         (rau--do 'river-output-v1 output-wl rau--state
                  (rau--ensure-ls-output output-wl))
         (rau--do 'river-seat-v1 seat-wl rau--state
                  (rau--ensure-ls-seat seat-wl))
         (rau--fe #'rau--tasks-enqueue #'run-hooks 'rau-ready-hook))))))

;;;; river-window-management-v1 Protocol
;;;; river-window-manager-v1 listeners
(defun rau--on-river-window-manager-v1-unavailable (_wm-wl _)
  (message "rau: WM event unavailable"))

(defun rau--on-river-window-manager-v1-finished (_wm-wl _)
  (message "rau: WM event finished"))

(defun rau--on-river-window-manager-v1-manage-start (wm-wl _)
  (rau--queue-send (rau--state-manage-queue rau--state))
  (setf (rau--state-manage-queue rau--state) nil)
  (rau--reconcile-frames)
  (rau--do rau--tag-new-external window-wl rau--state
           (rau--reconcile-new-external window-wl))
  ;; So far there will only ever be one seat, but why not?
  (rau--do 'river-seat-v1 seat-wl rau--state
           (rau--reconcile-focus seat-wl))

  (rau--request wm-wl 'manage-finish))

(defun rau--on-river-window-manager-v1-render-start (wm-wl _)
  (rau--queue-send (rau--state-render-queue rau--state))
  (setf (rau--state-render-queue rau--state) nil)
  (rau--render-frames)
  (rau--request wm-wl 'render-finish))

(defun rau--on-river-window-manager-v1-session-locked (_wm-wl _)
  (setf (rau--state-session-locked rau--state) t))

(defun rau--on-river-window-manager-v1-session-unlocked (_wm-wl _)
  (setf (rau--state-session-locked rau--state) nil)
  (rau--do 'river-seat-v1 seat-wl rau--state
           (rau--request-focus-for-seat seat-wl t)))

(defun rau--on-river-window-manager-v1-window (_wm-wl args)
  (pcase-let* (((map id) args)
               (client (rau--state-client rau--state))
               (window-wl (ewc-object-add client
                                          'river-window-v1
                                          id))
               (node-wl (ewc-object-add client 'river-node-v1))
               (window-data (rau--window-make :node-wl node-wl)))
    (setf (ewc-object-data window-wl) window-data)
    (rau--request window-wl 'get-node
                  `((id . ,(ewc-object-id node-wl))))))

(defun rau--on-river-window-manager-v1-output (_wm-wl args)
  (pcase-let* (((map id) args)
               (client (rau--state-client rau--state))
               (output-wl (ewc-object-add client 'river-output-v1 id)))
    (setf (ewc-object-data output-wl) (rau--output-make))
    (rau--fe #'rau--tasks-enqueue #'rau--task-assign-emacs-frame id)
    (rau--ensure-ls-output output-wl)))

(defun rau--on-river-window-manager-v1-seat (_wm-wl args)
  (pcase-let (((map id) args)
              (client (rau--state-client rau--state)))
    (when (ewc-object-first client 'river-seat-v1)
      (lgr-error rau--lgr "rau does not really support multi-seat"))
    (let* ((seat-wl (ewc-object-add client 'river-seat-v1 id)))
      (setf (ewc-object-data seat-wl) (rau--seat-make))
      (rau--ensure-ls-seat seat-wl))))

;;;; river-window-v1 listeners
(defun rau--on-river-window-v1-closed (window-wl _args)
  (when-let* (((ewc-object-tagged-p window-wl rau--tag-tiled)))
    (rau--fe #'rau--tasks-enqueue #'rau--task-kill-buffer (ewc-object-id window-wl)))
  (when-let* ((node-wl (rau--window-wl-node-wl window-wl)))
    (rau--request node-wl 'destroy))

  ;; Reset fullscreen on output if window was fullscreen.
  (when (ewc-object-tagged-p window-wl rau--tag-external)
    (rau--do 'river-output-v1 output-wl rau--state
      (when (eq (rau--output-wl-fullscreen-window-wl output-wl) window-wl)
        (setf (rau--output-wl-fullscreen-window-wl output-wl) nil)))))

(defun rau--on-river-window-v1-dimensions-hint (window-wl args)
  (pcase-let (((map min-width min-height max-width max-height) args))
    (setf (rau--window-wl-dimensions-hint-min window-wl) `(,min-width . ,min-height)
          (rau--window-wl-dimensions-hint-max window-wl) `(,max-width . ,max-height))))

(defun rau--on-river-window-v1-dimensions (window-wl args)
  (pcase-let* (((map width height) args)
               (dimensions `(,width . ,height)))
    (when-let* (((and (ewc-object-tagged-p window-wl rau--tag-floating)
                      (null (rau--window-wl-actual-dimensions window-wl))))
                (node-wl (rau--window-wl-node-wl window-wl))
                (output-id (rau--state-default-output-id rau--state))
                (client (rau--state-client rau--state))
                (output-wl (ewc-object-get client output-id))
                (o-pos (rau--position-for-outputframe output-wl))
                (o-dim (rau--dimensions-for-outputframe output-wl))
                (position (rau--apply-cons
                           (lambda (op od wd)
                             (+ op (/ od 2) (- (/ wd 2))))
                           o-pos o-dim dimensions)))
      (setf (rau--window-wl-absolute-position window-wl) position)
      (rau--render-enqueue node-wl 'set-position (rau--cons-as position 'x 'y))
      (rau--render-enqueue window-wl 'show))
    (setf (rau--window-wl-actual-dimensions window-wl) dimensions)))

(defun rau--on-river-window-v1-app-id (window-wl args)
  (pcase-let (((map app-id) args))
    (when-let* ((app-id (ewc-to-utf8 app-id)))
      (setf (rau--window-wl-app-id window-wl) app-id))))

(defun rau--new-outputframe-window (window-wl title)
  (unless (ewc-object-tagged-p window-wl rau--tag-outputframe)
    (lgr-debug rau--lgr "Discovered new Emacs frame by title: %s" title)
    (ewc-object-tag (rau--state-client rau--state)
                    window-wl rau--tag-outputframe)
    (rau--manage-enqueue window-wl 'inform-maximized)
    (rau--manage-enqueue window-wl 'set-tiled `((edges . ,rau--edges-all)))
    (let ((node-wl (rau--window-wl-node-wl window-wl)))
      (rau--manage-enqueue node-wl 'place-bottom))

    (rau--fe #'rau--tasks-enqueue #'rau--task-link-emacs-frame-to-window
                        title
                        (ewc-object-id window-wl))))

(defun rau--on-river-window-v1-title (window-wl args)
  "Handle title event for WINDOW-WL.
Also categorizes the window based on the title prefix into Emacs
outputframe or external window."
  (pcase-let* (((map title) args)
               (title (ewc-to-utf8 title))
	       (client (rau--state-client rau--state)))
    (setf (rau--window-wl-title window-wl) title)

    (if (string-prefix-p "rau-frame-" title)
        (rau--new-outputframe-window window-wl title)
      (unless (ewc-object-tagged-p window-wl rau--tag-external)
        (ewc-object-tag client window-wl rau--tag-external)
        (ewc-object-tag client window-wl rau--tag-new-external)))

    ;; Handle title updates for already categorized objects
    (when-let* (((ewc-object-tagged-p window-wl rau--tag-external))
                ((not (ewc-object-tagged-p window-wl rau--tag-new-external)))
                (name (rau--make-buffer-name
                       (rau--window-wl-app-id window-wl)
                       title)))
      (rau--fe #'rau--tasks-enqueue #'rau--task-rename-buffer
                          (ewc-object-id window-wl)
                          name))))

(defun rau--on-river-window-v1-parent (window-wl args)
  (pcase-let* (((map parent) args))
    (lgr-debug rau--lgr "parent event for id=%d title=%S parent=%S type-of parent=%S"
               (ewc-object-id window-wl)
               (rau--window-wl-title window-wl)
               parent
               (type-of parent))
    (when-let* ((client (rau--state-client rau--state))
                (parent-wl (ewc-object-get client parent)))
      (lgr-debug rau--lgr "Set parent for id=%d title=%S to id=%d title=%S"
                 (ewc-object-id window-wl)
                 (rau--window-wl-title window-wl)
                 (ewc-object-id parent-wl)
                 (rau--window-wl-title parent-wl))
      (setf (rau--window-wl-parent-wl window-wl) parent-wl))))

(defun rau--on-river-window-v1-fullscreen-requested (window-wl args)
  (when (ewc-object-tagged-p window-wl rau--tag-external)
    (pcase-let* (((map output) args)
                 (client (rau--state-client rau--state))
                 (output-wl
                  ;; Find output for fullscreen window
                  ;; 1. optional event arg output
                  ;; 2. output showing window-wl
                  ;; 3. default output
                  (or (ewc-object-get client output)
                      (when-let*
                          ((frame-wl (rau--frame-wl-for-extwin-wl window-wl)))
                        (rau--outframe-wl-output-wl frame-wl))
                      (ewc-object-get client (rau--state-default-output-id rau--state)))))
      (lgr-debug rau--lgr "Fullscreen requested for window %d, output %S."
        (ewc-object-id window-wl) output)
      (if (not output-wl)
          (lgr-error rau--lgr "Fullscreen requested for window %d, but no output found"
                     (ewc-object-id window-wl))
        (let ((current-fs (rau--output-wl-fullscreen-window-wl output-wl)))
          (when (and current-fs (not (eq current-fs window-wl)))
            (rau--fullscreen-exit current-fs output-wl)))
        (rau--fullscreen-enter window-wl output-wl)))))

(defun rau--on-river-window-v1-exit-fullscreen-requested (window-wl _args)
  (rau--do 'river-output-v1 output-wl rau--state
    (when (eq (rau--output-wl-fullscreen-window-wl output-wl) window-wl)
      (rau--fullscreen-exit window-wl output-wl))))

(defun rau--on-river-window-v1-unreliable-pid (window-wl args)
  (pcase-let* (((map unreliable-pid) args))
    (setf (rau--window-wl-pid window-wl) unreliable-pid)))

;;;; river-output-v1 listeners
(defun rau--on-river-output-v1-removed (output-wl _args)
  (when-let* ((frame-id (rau--output-wl-frame-id output-wl))
              (output-id (ewc-object-id output-wl)))
    (rau--fe #'rau--tasks-enqueue #'rau--task-delete-frame frame-id output-id))
  (when-let* ((ls-output-wl (rau--output-wl-ls-output-wl output-wl)))
    (rau--request ls-output-wl 'destroy)))

(defun rau--on-river-output-v1-position (output-wl args)
  (pcase-let (((map x y) args))
    (setf (rau--output-wl-position output-wl) `(,x . ,y))))

(defun rau--on-river-output-v1-dimensions (output-wl args)
  (pcase-let (((map width height) args))
    (setf (rau--output-wl-dimensions output-wl) `(,width . ,height))))

;;;; river-seat-v1 listeners

(defun rau--on-river-seat-v1-pointer-enter (seat-wl args)
  (pcase-let* (((map window) args))
    (setf (rau--seat-wl-pointer-in-window-id seat-wl) window)))

(defun rau--on-river-seat-v1-pointer-leave (seat-wl _args)
  (setf (rau--seat-wl-pointer-in-window-id seat-wl) nil))

(defun rau--on-river-seat-v1-window-interaction (seat-wl args)
  (pcase-let* (((map window) args))
    (lgr-debug rau--lgr "window interaction with %d" window)
    (rau--request-focus-for-seat seat-wl window)))

(defun rau--on-river-seat-v1-op-delta (seat-wl args)
  (pcase-let* (((map dx dy) args)
               (delta `(,dx . ,dy))
               (window-wl (rau--seat-wl-op-window-wl seat-wl)))
    (if (not window-wl)
        (lgr-error rau--lgr "op-delta but no op-window-wl")
      (setf (rau--seat-wl-delta seat-wl) delta)
      (funcall (rau--seat-wl-on-op-delta seat-wl) window-wl delta))))

;;;; river-pointer-binding-v1 listeners

(defun rau--on-river-pointer-binding-v1-pressed (pb-wl _args)
  (let* ((client (rau--state-client rau--state))
         (seat-wl (rau--pointer-binding-wl-seat-wl pb-wl))
         (window-id (rau--seat-wl-pointer-in-window-id seat-wl))
         (window-wl (ewc-object-get client window-id)))
    (lgr-debug rau--lgr "pb pressed: window-id=%S" window-id)
    (when-let* ((on-pressed (rau--pointer-binding-wl-on-pressed pb-wl)))
      (setf (rau--seat-wl-op-window-wl seat-wl) window-wl)
      (funcall on-pressed window-wl seat-wl))))

(defun rau--on-river-pointer-binding-v1-released (pb-wl _args)
  (lgr-debug rau--lgr "pb released")
  (let* ((seat-wl (rau--pointer-binding-wl-seat-wl pb-wl))
         (window-wl (rau--seat-wl-op-window-wl seat-wl))
         (delta (rau--seat-wl-delta seat-wl))
         (on-released (or (rau--pointer-binding-wl-on-released pb-wl)
                          (rau--seat-wl-on-op-end seat-wl))))
    (setf (rau--seat-wl-on-op-end seat-wl) nil
          (rau--seat-wl-on-op-delta seat-wl) nil
          (rau--seat-wl-op-window-wl seat-wl) nil)
    (when-let* (on-released)
      (funcall on-released window-wl seat-wl delta))))

;;;; river-xkb-bindings-v1 protocol
;;;; river-xkb-binding-v1 listeners
(defun rau--on-river-xkb-binding-v1-pressed (binding-wl _args)
  (unless (and (rau--state-session-locked rau--state)
               (not (rau--binding-wl-allow-when-locked binding-wl)))
    (let* ((event (rau--binding-wl-event binding-wl))
           (needs-focus (rau--binding-wl-needs-focus binding-wl)))
      (rau--fe #'rau--tasks-enqueue #'rau--task-consume-key-event event needs-focus)

      ;; If focus is with external window then switch to underlying emacs
      ;; frame such that following keypresses go to emacs
      (when-let* (needs-focus
                  (seat-wl (rau--binding-wl-seat-wl binding-wl))
                  (window-id (rau--seat-wl-focus-last-id seat-wl))
                  (client (rau--state-client rau--state))
                  (window-wl (ewc-object-get client window-id))
                  ((ewc-object-tagged-p window-wl rau--tag-external))
                  (target-wl (rau--frame-wl-for-extwin-wl window-wl)))
        (lgr-debug rau--lgr "switch focus to emacs frame for key pressed.")
        (rau--request-focus-for-seat seat-wl target-wl)))))

;;;; river-layer-shell-v1 protocol
;;;; river-layer-shell-output-v1 listeners
(defun rau--on-river-layer-shell-output-v1-non-exclusive-area (ls-output-wl args)
  (pcase-let (((map x y width height) args))
    (setf (rau--ls-output-wl-non-excl-position ls-output-wl) `(,x . ,y)
          (rau--ls-output-wl-non-excl-dimensions ls-output-wl) `(,width . ,height))))

;;;; river-layer-shell-seat-v1 listeners
(defun rau--on-river-layer-shell-seat-v1-focus-none (ls-seat-wl _args)
  "Give focus back to the last window that had it."
  (rau--request-focus-for-seat (ewc-object-data ls-seat-wl) t))

;;; Manage cycle

(defun rau--reconcile-frames ()
  "Ensure each output gets one maximized Emacs frame."
  (let ((client (rau--state-client rau--state)))
    (rau--do 'river-output-v1 output-wl rau--state
      (lgr-trace rau--lgr "reconcile output: id=%d." (ewc-object-id output-wl))
      (if-let* ((frame-id (rau--output-wl-frame-id output-wl))
                (frame-wl (cl-find
                           frame-id
                           (ewc-objects client rau--tag-outputframe)
                           :key #'rau--window-wl-frame-id)))
          (when-let* ((dimensions (rau--dimensions-for-outputframe output-wl))
                      ((not (equal dimensions (rau--window-wl-dimensions frame-wl)))))
            (lgr-trace rau--lgr "frame found: id=%d." (ewc-object-id frame-wl))
            (setf (rau--window-wl-dimensions frame-wl) dimensions)
            (rau--request frame-wl
                          'propose-dimensions
                          (rau--cons-as dimensions 'width 'height)))

        (lgr-debug rau--lgr "no frame found for output, waiting for client state.")))))

(defun rau--setup-window-floating (window-wl)
  (setf (rau--state-last-floating-window-id rau--state) (ewc-object-id window-wl))
  (rau--request window-wl 'set-tiled '((edges . 0)))
  ;; propose 0, allow window do decide its own dimensions
  (rau--request window-wl 'propose-dimensions '((width . 0) (height . 0)))
  (rau--request window-wl 'use-csd)
  ;; TODO make border customizable
  (let* ((border-width 1))
    (rau--request window-wl 'set-borders `((edges . ,rau--edges-all)
					   (width . ,border-width)
					   (r . #xffffffff) (g . 0) (b . 0)
					   (a . #xffffffff)))
    ;; There's a race condition since the default-output-id could change before
    ;; the window gets positioned in the dimensions event.
    (when-let* ((output-id (rau--state-default-output-id rau--state))
		(client (rau--state-client rau--state))
		(output-wl (ewc-object-get client output-id))
		(o-dim (rau--dimensions-for-outputframe output-wl))
		(max-dim (rau--apply-cons #'- o-dim (+ 10 border-width))))
      (rau--request window-wl 'set-dimension-bounds
                    (rau--cons-as max-dim 'max-width 'max-height))))
  (when-let* ((node-wl (rau--window-wl-node-wl window-wl)))
    (rau--request node-wl 'place-top)))

(defun rau--reconcile-new-external (window-wl)
  (let* ((id (ewc-object-id window-wl))
         (max (rau--window-wl-dimensions-hint-max window-wl))
         (min (rau--window-wl-dimensions-hint-min window-wl))
         (parent-wl (rau--window-wl-parent-wl window-wl))
         (title (rau--window-wl-title window-wl))
         (floating (or
                    (ewc-object-p parent-wl)
                    (and max
                         (not (equal max '(0 . 0)))
                         (equal min max))))
         (client (rau--state-client rau--state)))
    (lgr-debug rau--lgr
      "New external window: id=%d title=%S max=%S min=%S parent=%S floating=%S"
      id title max min (not (null parent-wl)) floating)
    (ewc-object-untag client window-wl rau--tag-new-external)
    (ewc-object-tag client window-wl (if floating rau--tag-floating rau--tag-tiled))
    (if floating
        (rau--setup-window-floating window-wl)
      (rau--request window-wl 'set-tiled `((edges . ,rau--edges-all)))
      (rau--fe #'rau--tasks-enqueue #'rau--task-setup-new-external-window
               id
               (rau--make-buffer-name
                (rau--window-wl-app-id window-wl)
                title)))))

(defun rau--queue-send (queue)
  "Send the requests from the given QUEUE."
  (let ((client (rau--state-client rau--state))
        (requests (nreverse queue)))
    (dolist (request requests)
      (pcase-let* ((`(,obj-or-id ,rq ,args) request)
                   (object-id (if (ewc-object-p obj-or-id)
                                  (ewc-object-id obj-or-id)
                                obj-or-id)))
        (if-let* ((object-wl (ewc-object-get client object-id)))
            (rau--request object-wl rq args)
          (lgr-error rau--lgr "enqueued rq on destroyed obj: %S %S %S" object-id rq args))))))

;;; Render cycle

(defun rau--render-frames ()
  "Run the render-sequence reconciliation for frames."
  (rau--do rau--tag-outputframe frame-wl rau--state
           (when-let* ((output-wl (rau--outframe-wl-output-wl frame-wl))
                       (position (rau--position-for-outputframe output-wl))
                       ((not (equal position (rau--window-wl-absolute-position frame-wl))))
                       (node-wl (rau--window-wl-node-wl frame-wl))
                       (frame-id (rau--window-wl-frame-id frame-wl))
                       (client (rau--state-client rau--state)))
             (lgr-trace rau--lgr "render frame %d for output %d. frame-id=%s"
                      (ewc-object-id frame-wl)
                      (ewc-object-id output-wl)
                      frame-id)
             (setf (rau--window-wl-absolute-position frame-wl) position)
             (rau--request node-wl 'set-position (rau--cons-as position 'x 'y))
             (rau--fe #'rau--task-set-frame-position frame-id position)
             (dolist (window-wl (ewc-objects client rau--tag-tiled))
               (when-let* ((win-position (rau--window-wl-position window-wl))
                           ((equal frame-id (rau--window-wl-frame-id window-wl))))
                 (lgr-trace rau--lgr "Reposition window id=%d"
                            (ewc-object-id window-wl))
                 (rau--update-window-tiled-position window-wl win-position frame-wl))))))

;;; Receive fe-ui-state

(defun rau--update-window-tiled-position (window-wl win-position &optional frame-wl)
  (let* ((node-wl (rau--window-wl-node-wl window-wl))
         (frame-wl (or frame-wl (rau--frame-wl-for-extwin-wl window-wl)))
         (_ (unless frame-wl
              (error "No frame-wl found for frame-id=%S"
                     (rau--window-wl-frame-id window-wl))))
         (output-wl (rau--outframe-wl-output-wl frame-wl))
         (frame-node-wl (rau--window-wl-node-wl frame-wl))
         (frame-node-id (ewc-object-id frame-node-wl))
         (old-position (rau--window-wl-position window-wl))
         (frame-position (rau--position-for-outputframe output-wl))
         (absolute-position (rau--apply-cons #'+ win-position frame-position)))
    (when (not (equal absolute-position (rau--window-wl-absolute-position window-wl)))
      (setf (rau--window-wl-absolute-position window-wl) absolute-position
            (rau--window-wl-position window-wl) win-position)
      (unless old-position
        (rau--render-enqueue window-wl 'show))
      (rau--render-enqueue node-wl 'set-position (rau--cons-as absolute-position 'x 'y))
      ;; Place window above the Emacs outputframe window but not at the top
      ;; In theory this should leave the top for floating windows
      (rau--render-enqueue node-wl 'place-above `((other . ,frame-node-id)))
      t)))

(defun rau--update-window-tiled (window-wl frame-id position dimensions)
  (lgr-trace rau--lgr "Updating window id=%d frame-id=%s position=%S dimensions=%S"
    (ewc-object-id window-wl) frame-id position dimensions)
  (let ((dirty))
    ;; frame-id must be updated before updating position!
    (setf (rau--window-wl-frame-id window-wl) frame-id)
    (unless (equal dimensions (rau--window-wl-dimensions window-wl))
      (rau--manage-enqueue window-wl
                           'propose-dimensions
                           (rau--cons-as dimensions 'width 'height))
      (rau--render-enqueue window-wl 'set-clip-box
                         `((x . 0)
                           (y . 0)
                           (width . ,(car dimensions))
                           (height . ,(cdr dimensions))))
      (setf (rau--window-wl-dimensions window-wl) dimensions
            dirty t))
    (condition-case-unless-debug err
        (when (rau--update-window-tiled-position window-wl position)
          (setq dirty t))
      (error (lgr-error rau--lgr "Error positioning window id=%d: %S"
                        (ewc-object-id window-wl) err)))
    dirty))

(defun rau--update-fe-ui-state (state)
  (pcase-let* ((client (rau--state-client rau--state))
               (`[,frames ,wins] state)
               (dirty nil)
               (frame-without-window nil)
               (visible nil))
    (lgr-debug rau--lgr "Update fe-ui state %d frames, %d wins"
               (length frames) (length wins))
    (dolist (frame frames)
      (pcase-let* ((`[,frame-id ,window-id ,output-id] frame)
                   (window-wl (ewc-object-get client window-id))
                   (output-wl (ewc-object-get client output-id)))
        (lgr-debug rau--lgr "Updating frame frame-id=%S window-id=%S output-id=%S"
                   frame-id window-id output-id)
        (if window-wl
            (setf (rau--window-wl-frame-id window-wl) frame-id)
          (setf frame-without-window t))
        (when output-wl
          (setf (rau--output-wl-frame-id output-wl) frame-id))))
    (dolist (win wins)
      (pcase-let* ((`[,window-id ,frame-id ,position ,dimensions] win)
                   (window-wl (ewc-object-get client window-id)))
        (push window-id visible)
        (when (and window-wl
                   (rau--update-window-tiled window-wl frame-id position dimensions))
          (setq dirty t))))
    ;; Hide all tiled windows that still have a position and were not received
    (dolist (window-wl (ewc-objects client rau--tag-tiled))
      (when (and (or frame-without-window (rau--window-wl-position window-wl))
                 (not (member (ewc-object-id window-wl) visible)))
        (rau--render-enqueue window-wl 'hide)
        (setf (rau--window-wl-absolute-position window-wl) nil
              (rau--window-wl-dimensions window-wl) nil
              (rau--window-wl-frame-id window-wl) nil
              (rau--window-wl-position window-wl) nil
              dirty t)))
    (when dirty (rau--mark-manage-dirty))))

(defun rau--connect-river ()
  (let* ((interfaces (rau--read-protocols))
         (client (ewc-start interfaces "rau--on-")))
    (setq rau--state (rau--state-make :client client))))

;;; Remote Procedure Call communication with Frontend

(defun rau--rpc-server-log (_server connection msg)
  "React to CONNECTION from Rau frontend, log MSG."
  (rau--rpc-accept-connection connection msg)
  (rau--connect-river))

(defun rau-be-main ()
  "Entry point for the backend subprocess."
  (let ((sock-file (pop command-line-args-left))
        (coding-system-for-read 'utf-8-emacs-unix)
        (coding-system-for-write 'utf-8-emacs-unix))
    (lgr-info rau--lgr "creating socket at %S" sock-file)
    (make-network-process
     :name "rau-be-rpc"
     :service nil
     :local sock-file
     :server t
     :filter #'rau--rpc-filter
     :noquery t
     :log #'rau--rpc-server-log))

  (lgr-debug rau--lgr "Socket created"))

(provide 'rau-be)
;;; rau-be.el ends here
;; Local Variables:
;; package-lint-main-file: "rau.el"
;; End:
