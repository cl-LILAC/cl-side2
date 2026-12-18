;;;; cl-side2.asd — Pure Common Lisp client library for SIDE2 (side2.v2 & side2.phone.v1)

(asdf:defsystem "cl-side2/core"
  :description "Pure-CL deterministic SIDE2 protocol codec, CLOS model, reducer, and mock transport (zero socket/FFI deps)"
  :version "0.1.0"
  :license "MIT"
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "package")
     (:file "json")
     (:file "ws-frame")
     (:file "frame-binary")
     (:file "model")
     (:file "transport")
     (:file "client")
     (:file "desktop")
     (:file "mock-transport")))))

(asdf:defsystem "cl-side2/transport"
  :description "Non-blocking RFC 6455 WebSocket transports over AF_UNIX and AF_INET (Happy-Eyeballs) for cl-side2"
  :version "0.1.0"
  :license "MIT"
  :depends-on ("cl-side2/core" "sb-bsd-sockets")
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "tls")
     (:file "socket-io")
     (:file "ws-unix")
     (:file "ws-tcp")))))

(asdf:defsystem "cl-side2"
  :description "Pure Common Lisp client library for SIDE2 (core + UNIX/TCP WebSocket transports)"
  :version "0.1.0"
  :license "MIT"
  :depends-on ("cl-side2/core" "cl-side2/transport"))
