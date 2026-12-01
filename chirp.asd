;;;; chirp.asd -- a bitchat client in Common Lisp: the BLE mesh chat's wire protocol, over whatever moves the bytes.

(defsystem "chirp"
  :description "bitchat's mesh protocol: packets, signed announces and public messages, fragments, relaying."
  :license "MIT"
  :depends-on ("natrium" "cram")
  :serial t
  :components ((:module "src"
                :components ((:file "package")
                             (:file "packet")
                             (:file "identity")
                             (:file "mesh"))))
  :in-order-to ((test-op (test-op "chirp/test"))))

;; the tests (bin/test): three nodes in a line, no radios.  test/core.lisp is a script in
;; the chirp package, LOADed as it is; it signals an error on a failure.
(defsystem "chirp/test"
  :depends-on ("chirp")
  :perform (test-op (o c) (load (system-relative-pathname "chirp" "test/core.lisp"))))

;; the chat on the phone: native screens over kiln-native (vessel's ios-native.lisp, loaded by the world first)
(defsystem "chirp/app"
  :depends-on ("chirp")
  :components ((:module "src" :components ((:file "app")))))

;; the chat in a glass window, for a desktop (modus on Windows: its radio is net/win32-ble.lisp)
(defsystem "chirp/glass"
  :depends-on ("chirp" "glass" "glass/text")
  :components ((:module "src" :components ((:file "glass")))))
