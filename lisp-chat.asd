;; Common Lisp Script
;; Manoel Vilela

(defpackage :lisp-chat/system
  (:use :cl :asdf :uiop)
  (:export :*author*
           :*version*
           :*build-metadata*
           :*license*
           :custom-system-class
           :component-build-metadata))

(in-package :lisp-chat/system)

(defvar *lisp-chat-default-version* "0.7.0")
(defvar *lisp-chat-default-build-metadata* "-dev")

(defun version-separator (version)
  (or (search "-" version)
      (search "+" version)))

(defun lisp-chat-parse-version (version)
  (let ((index (version-separator version)))
    (if version
        (subseq version 0 index)
        *lisp-chat-default-version*)))

(defun lisp-chat-parse-build-metadata (version)
  (let ((index (version-separator version)))
    (cond ((and version index) (subseq version index))
          ((and version) "")
          (t *lisp-chat-default-build-metadata*))))

(defvar *author* "Manoel Vilela")
(defvar *version* (lisp-chat-parse-version (uiop:getenv "APP_VERSION")))
(defvar *build-metadata* (lisp-chat-parse-build-metadata (uiop:getenv "APP_VERSION")))
(defvar *license* "MIT")

(defclass custom-system-class (asdf:system)
  ((build-metadata :initarg :build-metadata
                   :accessor component-build-metadata
                   :initform nil)))

(in-package #:asdf-user)

(asdf:defsystem :lisp-chat/server
  :class lisp-chat/system:custom-system-class
  :author #.lisp-chat/system:*author*
  :description "An experimental chat irc-like: server"
  :version #.lisp-chat/system:*version*
  :build-metadata #.lisp-chat/system:*build-metadata*
  :license #.lisp-chat/system:*license*
  :depends-on ("usocket"
               "bordeaux-threads"
               "isolated"
               "clack"
               "clack-handler-hunchentoot"
               "websocket-driver"
               "yason"
               "uuid"
               "ningle"
               "lack"
               "cl-web-push"
               "lack-middleware-static")
  :pathname "src"
  :components ((:file "config")
               (:module "server"
                :depends-on ("config")
                :components ((:file "package")
                             (:file "models" :depends-on ("package"))
                             (:file "strings" :depends-on ("package"))
                             (:file "formatter" :depends-on ("package" "models" "strings"))
                             (:file "base" :depends-on ("package" "models" "formatter" "strings"))
                             (:file "storage" :depends-on ("package" "base"))
                             (:file "notifications" :depends-on ("package" "base" "storage"))
                             (:file "net" :depends-on ("base" "storage" "notifications"))
                             (:file "dm" :depends-on ("package" "base" "storage" "net" "notifications"))
                             (:file "commands" :depends-on ("package" "base" "dm"))
                             (:file "tcp" :depends-on ("net" "base" "dm" "commands"))
                             (:file "api" :depends-on ("base" "commands"))
                             (:file "web" :depends-on ("net" "base" "dm" "commands" "api"))
                             (:file "main" :depends-on ("tcp" "web" "net" "dm" "notifications"))))
               (:module "static"
                :pathname "static/")))

(asdf:defsystem :lisp-chat/client
  :class lisp-chat/system:custom-system-class
  :author #.lisp-chat/system:*author*
  :description "An experimental chat irc-like: client (readline)"
  :version #.lisp-chat/system:*version*
  :build-metadata #.lisp-chat/system:*build-metadata*
  :license #.lisp-chat/system:*license*
  :depends-on ("usocket"
               "cl-readline"
               "bordeaux-threads"
               "websocket-driver-client")
  :pathname "src"
  :components ((:file "config")
               (:file "client/net" :depends-on ("config"))
               (:file "client/readline" :depends-on ("config" "client/net"))))

(asdf:defsystem :lisp-chat/tui
  :class lisp-chat/system:custom-system-class
  :author #.lisp-chat/system:*author*
  :description "An experimental chat irc-like: client (TUI)"
  :version #.lisp-chat/system:*version*
  :build-metadata #.lisp-chat/system:*build-metadata*
  :license #.lisp-chat/system:*license*
  :depends-on ("usocket"
               "tuition"
               "cl-ppcre"
               "bordeaux-threads"
               "websocket-driver-client")
  :pathname "src"
  :components ((:file "config")
               (:file "client/net" :depends-on ("config"))
               (:file "client/tui" :depends-on ("config" "client/net"))))


(asdf:defsystem :lisp-chat/admin
  :class lisp-chat/system:custom-system-class
  :author #.lisp-chat/system:*author*
  :description "Admin tools for lisp-chat"
  :version #.lisp-chat/system:*version*
  :build-metadata #.lisp-chat/system:*build-metadata*
  :license #.lisp-chat/system:*license*
  :depends-on ("lisp-chat/server"
               "clingon")
  :pathname "src"
  :components ((:file "admin")))


(asdf:defsystem :lisp-chat
  :class lisp-chat/system:custom-system-class
  :author #.lisp-chat/system:*author*
  :description "An experimental chat irc-like"
  :version #.lisp-chat/system:*version*
  :build-metadata #.lisp-chat/system:*build-metadata*
  :license #.lisp-chat/system:*license*
  :depends-on ("lisp-chat/client"
               "lisp-chat/server"
               "lisp-chat/admin")
  :in-order-to ((test-op (test-op "lisp-chat/tests"))))

(asdf:defsystem :lisp-chat/tests
  :author #.lisp-chat/system:*author*
  :license #.lisp-chat/system:*license*
  :depends-on ("lisp-chat/server"
               "parachute"
               "dexador"
               "yason")
  :pathname "tests"
  :components ((:file "package")
               (:file "main" :depends-on ("package"))
               (:file "unit" :depends-on ("main"))
               (:file "integration" :depends-on ("main"))
               (:file "api" :depends-on ("main"))
               (:file "push-notifications" :depends-on ("main" "integration" "api"))
               (:file "dm" :depends-on ("main" "integration" "api")))
  :perform (test-op (o c) (symbol-call :lisp-chat/tests :run-tests)))
