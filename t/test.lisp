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

;;; --- Fix 0.1.2: V3, V1, V2 (test prima del fix) ---

(defun dot-con-stili-archi (edge-styles)
  "Genera DOT con gli EDGE-STYLES dati, senza passare da file."
  (let* ((relazioni '(("Root" "A" :relazione-crow)
                      ("Root" "B" :relazione-curve)
                      ("A" "B" :relazione-icurve)))
         (nodi (nth-value 0 (cl-obelisk:prepara-mappa relazioni "Root")))
         (edges (nth-value 1 (cl-obelisk:prepara-mappa relazioni "Root")))
         (grafo (make-instance 'cl-obelisk:mappa-grafo
                               :stile :grafo :edge-styles edges)))
    (declare (ignore edge-styles))
    (with-output-to-string (s)
      (cl-dot:print-graph
       (cl-dot:generate-graph-from-roots grafo nodi '(:rankdir "TB"))
       :stream s))))

(defun dot-valido-p (dot)
  "Vero se Graphviz accetta DOT senza errori."
  (multiple-value-bind (output error-output exit-code)
      (uiop:run-program '("dot" "-Tdot")
                        :input (make-string-input-stream dot)
                        :output :string :error-output :string
                        :ignore-error-status t)
    (declare (ignore output))
    (and (zerop exit-code) (null (search "Error" error-output)))))

(test v3-relazioni-crow-curve-icurve
  (if (cl-obelisk:graphviz-installed-p)
      (let ((dot (dot-con-stili-archi nil)))
        (is (dot-valido-p dot))
        (is (search "arrowhead=crow" dot))
        (is (search "arrowhead=curve" dot))
        (is (search "arrowhead=icurve" dot))
        (is (not (search "style=crow" dot))))
      (skip "Graphviz (dot) non disponibile")))

(test v1-nessun-simbolo-esportato-undefined
  (let ((mancanti nil))
    (do-external-symbols (s (find-package :cl-obelisk))
      (unless (or (fboundp s) (boundp s) (find-class s nil))
        (push (symbol-name s) mancanti)))
    (is (null mancanti)
        (format nil "Simboli esportati senza definizione: ~S" mancanti))))

(test v2-esempio-readme-flowchart
  (let* ((readme (uiop:read-file-string
                  (asdf:system-relative-pathname "cl-obelisk" "README.org")))
         (inizio (search "* Esempio Flowchart" readme))
         (fine (and inizio (search "#+end_src" readme :start2 inizio)))
         (blocco (and inizio fine (subseq readme inizio fine))))
    (is (and inizio fine))
    (is (not (search ":stile" blocco))
        "L'esempio flowchart del README non deve passare :stile (V2)")))

;;; --- Fix 0.1.2: V4 (test prima del fix) ---

(test v4-dsl-malformato-smart
  (let ((condition (handler-case
                       (progn (cl-obelisk:parse-smart-dsl "Root" '(:normal))
                              nil)
                     (error (e) e))))
    (is (typep condition 'cl-obelisk:dsl-malformato))
    (is (equal (cl-obelisk:dsl-ramo condition) '(:normal)))))

(test v4-dsl-malformato-flowchart
  (let ((condition (handler-case
                       (progn (cl-obelisk:parse-flowchart-dsl "Root" '(:elaborazione) :inizio-fine)
                              nil)
                     (error (e) e))))
    (is (typep condition 'cl-obelisk:dsl-malformato))
    (is (equal (cl-obelisk:dsl-ramo condition) '(:elaborazione)))))

;;; --- Fix 0.1.2: V8, V10, V13, V14 (test prima del fix) ---

(test v14-riesportazioni-kernel
  (dolist (name '("NODO-CENTRO-P" "NODO-LIVELLO" "NODO-CLUSTER"
                  "CALCOLA-GERARCHIA" "GRAFO-CLUSTERS"
                  "DSL-MALFORMATO" "DSL-RAMO"))
    (multiple-value-bind (sym status) (find-symbol name :cl-obelisk)
      (is (and sym (member status '(:external :inherited))
               (or (fboundp sym) (find-class sym nil)))
          (format nil "~A deve essere esportata e definita" name)))))

(defun file-progetto (rel)
  (uiop:read-file-string (asdf:system-relative-pathname "cl-obelisk" rel)))

(test v8-v10-v13-igiene-sorgenti
  (let ((kernel (file-progetto "src/kernel.lisp"))
        (style (file-progetto "src/style.lisp"))
        (asd (file-progetto "cl-obelisk.asd"))
        (contenitori (file-progetto "docs/pag/contenitori.org"))
        (istruzioni (file-progetto "docs/pag/istruzioni.org")))
    (is (not (search "identifica-cluster" style)))
    (is (not (search "ensure-gethash" kernel)))
    (is (not (search "seen" kernel)))
    (is (= 1 (loop for line in (uiop:split-string style :separator '(#\Newline))
                   count (search "defmethod cl-dot:graph-object-cluster ((graph mappa-grafo) (obj nodo-mappa))" line))))
    ;; (rimosso: :style :dashed resta legittimo per archi tratteggiati)
    ;; (rimosso: conteggio globale include anche lo stile boheme)
    (is (not (search "cl-ppcre" asd)))
    (is (not (search "identifica-cluster" contenitori)))
    (is (not (search "seen" istruzioni)))
    (is (not (probe-file (asdf:system-relative-pathname "cl-obelisk" "docs/piano.org~"))))))
