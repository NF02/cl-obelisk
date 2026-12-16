(asdf:defsystem "cl-obelisk"
  :description "Generatore di mappe concettuali da DSL tramite Graphviz."
  :version "0.1.2"
  :author "Nicola Ferru"
  :license "GPLv3"

  :depends-on
  (:cl-dot
   :uiop
   :cl-ppcre)

  :components
  ((:module "src"
    :serial t
    :components
    ((:file "kernel")
     (:file "style")
     (:file "api")
     (:file "cl-obelisk"))))

  :in-order-to ((test-op (test-op "cl-obelisk/tests")))

  :long-description
  #.(uiop:read-file-string
     (uiop:subpathname
      (or *load-pathname* *compile-file-pathname*)
      "README.org")))

(asdf:defsystem "cl-obelisk/tests"
  :description "Suite di test di cl-obelisk (fiveam)."
  :version "0.1.2"
  :author "Nicola Ferru"
  :license "GPLv3"
  :depends-on ("cl-obelisk" "fiveam")
  :components ((:module "t"
                :components ((:file "test"))))
  :perform (test-op (o c)
             ;; fiveam:run! restituisce un booleano: non solleva in caso di
             ;; fallimento. Senza questo controllo test-op sarebbe sempre verde.
             ;; La keyword :cl-obelisk non troverebbe la suite: get-test indicizza
             ;; per simbolo, quindi si risolve il simbolo nel package di test.
             (let ((suite (find-symbol "CL-OBELISK" "CL-OBELISK/TESTS")))
               (unless (and suite (uiop:symbol-call :fiveam :run! suite))
                 (error "cl-obelisk: test falliti o suite non trovata")))))
