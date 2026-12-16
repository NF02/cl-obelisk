;;;; cl-obelisk — test
;;;; Regola 4: ogni funzionalità o correzione ha un test che la copre.

(defpackage :cl-obelisk/tests
  (:use :cl :fiveam)
  (:export #:cl-obelisk))
(in-package :cl-obelisk/tests)

(def-suite cl-obelisk
  :description "Test di cl-obelisk: parser, preparazione, DOT ed esempi.")
(in-suite cl-obelisk)

(defun relazioni-semplice ()
  (cl-obelisk:parse-smart-dsl "Root" '(:normal "A" "B")))

(defun nodo-con-id (nodi id)
  (find id nodi :key #'cl-obelisk:nodo-id :test #'string=))

;;; --- Parser Smart-DSL (test puri) ---

(test parse-stringa
  (is (equal (cl-obelisk:parse-smart-dsl "Root" "A")
             '(("Root" "A" :default :cluster nil)))))

(test parse-lista
  (is (equal (relazioni-semplice)
             '(("Root" "A" :normal :cluster nil)
               ("A" "B" :default :cluster nil)))))

(test parse-contenitore
  (let ((rel (cl-obelisk:parse-smart-dsl "Root" '(:contenitore "Infra" "A" "B"))))
    (is (= 3 (length rel)))
    (is (equal (first rel) '("Root" "Infra" :default :cluster "Infra")))
    (is (equal (second rel) '("Infra" "A" :default :cluster "Infra")))
    (is (equal (third rel) '("Infra" "B" :default :cluster "Infra")))))

(test parse-ponte
  (let ((rel (cl-obelisk:parse-smart-dsl "Root" '(:ponte "A" "B"))))
    (is (= 1 (length rel)))
    (is (equal (first rel) '("A" "B" :default :cluster nil)))))

(test parse-ciclo-verso-la-radice
  (let ((rel (cl-obelisk:parse-smart-dsl "Root" '(:normal "A" (:normal "Root")))))
    (is (= 2 (length rel)))
    (is (equal (second rel) '("A" "Root" :normal :cluster nil)))))

;;; --- Preparazione e utilità (test puri) ---

(test prepara-mappa-nodi-e-archi
  (multiple-value-bind (nodi edges) (cl-obelisk:prepara-mappa (relazioni-semplice) "Root")
    (is (= 3 (length nodi)))
    (let ((root (nodo-con-id nodi "Root"))
          (a (nodo-con-id nodi "A")))
      (is (cl-obelisk.kernel:nodo-centro-p root))
      (is (= 1 (length (cl-obelisk:nodo-figli root))))
      (is (eq a (first (cl-obelisk:nodo-figli root))))
      (is (equal (gethash (cons "Root" "A") edges) '(:normal :constraint t))))))

(test calcola-spaziatura-adattiva
  (let ((s (cl-obelisk:calcola-spaziatura 100)))
    (is (< (abs (- (first s) 0.4)) 1e-6))
    (is (< (abs (- (second s) 0.52)) 1e-6))))

(test render-lisp-math-greco
  (is (string= (cl-obelisk:render-lisp-math "$\\alpha + \\beta = \\pi$")
               "α + β = π")))

;;; --- DOT: struttura, non coordinate ---

(defun dot-da-relazioni (rel)
  (let* ((nodi (nth-value 0 (cl-obelisk:prepara-mappa rel "Root")))
         (edges (nth-value 1 (cl-obelisk:prepara-mappa rel "Root")))
         (grafo (make-instance 'cl-obelisk:mappa-grafo
                               :stile :tecnico :edge-styles edges)))
    (with-output-to-string (s)
      (cl-dot:print-graph
       (cl-dot:generate-graph-from-roots grafo nodi '(:rankdir "TB"))
       :stream s))))

(test dot-struttura-nodi-e-archi
  (let ((dot (dot-da-relazioni (relazioni-semplice))))
    (is (search "label=\"A\"" dot))
    (is (search "label=\"B\"" dot))
    (is (search "->" dot))))

;;; --- Integrazione con Graphviz ed esempi della documentazione ---

(defmacro with-dir-base ((var) &body body)
  "Directory temporanea, rimossa anche in caso di errore."
  `(let ((,var (uiop:merge-pathnames*
                (format nil "cl-obelisk-test-~A/" (random 1000000000))
                (uiop:temporary-directory))))
     (ensure-directories-exist ,var)
     (unwind-protect
          (progn ,@body)
       (uiop:delete-directory-tree ,var :validate t :if-does-not-exist :ignore))))

(test genera-da-dsl-dot
  (if (cl-obelisk:graphviz-installed-p)
      (with-dir-base (dir)
        (cl-obelisk:genera-da-dsl "test-mappa"
                                  '("Root" (:normal "A") (:importante "B"))
                                  :formato :dot :dir-base (namestring dir))
        (let ((file (uiop:merge-pathnames* "dot/test-mappa.dot" dir)))
          (is (probe-file file))
          (is (search "A" (uiop:read-file-string file)))))
      (skip "Graphviz (dot) non disponibile")))

(test esempio-readme-mappa
  (if (cl-obelisk:graphviz-installed-p)
      (with-dir-base (dir)
        (cl-obelisk:genera-da-dsl "mia_mappa"
                                  '("Obelisk"
                                    (:normal "Creativo"
                                     (:normal "Senza Regole" "Obelisk"))
                                    (:importante "Semplice" "Veloce"))
                                  :carta :a4 :formato :dot
                                  :dir-base (namestring dir))
        (is (probe-file (uiop:merge-pathnames* "dot/mia_mappa.dot" dir))))
      (skip "Graphviz (dot) non disponibile")))

(test esempio-flowchart-base
  (if (cl-obelisk:graphviz-installed-p)
      (with-dir-base (dir)
        ;; La forma con :stile del README sarà coperta dal fix V2.
        (cl-obelisk:genera-flowchart "algoritmo"
                                     '("Mio Programma"
                                       (:inizio-fine "Inizio")
                                       (:elaborazione "x = 5")
                                       (:condizione "x > 0?"
                                        (:elaborazione "x = x - 1")
                                        (:inizio-fine "Fine")))
                                     :formato :dot :dir-base (namestring dir))
        (is (probe-file (uiop:merge-pathnames* "dot/algoritmo.dot" dir))))
      (skip "Graphviz (dot) non disponibile")))
