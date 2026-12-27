;;; cl-obelisk - Kernel
;;; Copyright (C) 2026 Nicola Ferru Aka NFVblog
;;; License: GPLv3

(defpackage :cl-obelisk.kernel
  (:use :cl)
  (:export #:nodo-mappa
					 #:mappa-grafo
					 #:nodo-id
					 #:nodo-livello
					 #:nodo-centro-p
					 #:nodo-cluster
					 #:nodo-tipo
					 #:nodo-figli
					 #:grafo-stile
					 #:grafo-edge-styles
					 #:grafo-clusters
					 #:string-replace-all
					 #:render-lisp-math
					 #:nodo-id-sanitizzato
					 #:risolvi-formato-carta
					 #:risolvi-dimensioni
					 #:calcola-spaziatura
					 #:calcola-gerarchia
					 #:dsl-malformato #:dsl-ramo #:formato-sconosciuto #:formato-valore
					 #:parse-smart-dsl
					 #:parse-flowchart-dsl
					 #:prepara-mappa
					 #:prepara-mappa-flowchart
					 #:graphviz-installed-p)
  (:documentation "Kernel del sistema cl-obelisk: classi, parser DSL e utilità"))

(in-package :cl-obelisk.kernel)

(defclass nodo-mappa ()
  ((id       :initarg :id       :accessor nodo-id                     :documentation "Etichetta originale (LaTeX ammesso).")
   (livello  :initarg :livello  :initform 0   :accessor nodo-livello  :documentation "Profondità nella gerarchia.")
   (centro-p :initarg :centro-p :initform nil :accessor nodo-centro-p :documentation "Vero se è il nodo radice.")
   (cluster  :initarg :cluster  :initform nil :accessor nodo-cluster  :documentation "Contenitore di nodi")
   (tipo     :initarg :tipo     :initform nil :accessor nodo-tipo     :documentation "Tipo del nodo per flowchart: :inizio-fine, :modalità-di-interazione, :elaborazione, :condizione.")
   (figli    :initform nil      :accessor nodo-figli                  :documentation "Lista di istanze nodo-mappa collegate."))
  (:documentation "Nodo di una mappa concettuale, con identità, livello gerarchico e collegamenti ai figli."))

(defclass mappa-grafo (cl-dot:graph)
  ((stile        :initarg :stile        :accessor grafo-stile)
   (edge-styles  :initarg :edge-styles  :accessor grafo-edge-styles)
   (cluster-objs :initform (make-hash-table :test 'equal) :accessor grafo-clusters))
  (:documentation "Grafo CL-DOT specializzato per il rendering di mappe concettuali con stili e cluster."))

(defun string-replace-all (old new string)
  "Sostituisce tutte le occorrenze di OLD con NEW nella stringa STRING."
  (with-output-to-string (out)
    (loop with old-len = (length old)
					for start = 0 then (+ pos old-len)
					for pos = (search old string :start2 start)
					do (write-string (subseq string start (or pos (length string))) out)
					while pos
					do (write-string new out))))

(defun render-lisp-math (label)
  "Converte comandi LaTeX math (\\frac, \\sqrt, lettere greche) in testo semplice."
  (unless (and (stringp label) (plusp (length label)) (char= (char label 0) #\$))
    (return-from render-lisp-math label))
  (let ((res (remove #\$ label))
        (mappa '(("\\frac" . "") ("\\sqrt" . "√") ("\\sum" . "Σ")
                 ("\\int" . "∫") ("\\infty" . "∞")
                 ("\\alpha" . "α") ("\\beta" . "β") ("\\pi" . "π")
                 ("{" . "(") ("}" . ")"))))
    (dolist (pair mappa)
      (setf res (string-replace-all (car pair) (cdr pair) res)))
    (remove #\\ res)))

(defun nodo-id-sanitizzato (nodo)
  "Restituisce un ID alfanumerico sicuro per Graphviz anteponendo 'n'."
  (concatenate 'string "n"
               (remove-if-not #'alphanumericp
                              (string-replace-all " " "" (nodo-id nodo)))))

(define-condition formato-sconosciuto (error)
  ((formato :initarg :formato :reader formato-valore))
  (:report (lambda (c s)
             (format s "cl-obelisk: formato carta sconosciuto: ~S" (formato-valore c))))
  (:documentation "Segnala un formato carta non riconosciuto."))

(defun risolvi-formato-carta (formato)
  "Converte una keyword di formato in stringa dimensioni Graphviz (es. \"8.3,11.7!\")."
  (case formato
    (:a4 "8.3,11.7!")
    (:a4-or "11.7,8.3!")
    (:a3 "11.7,16.5!")
    (:a3-or "16.5,11.7!")
    (:a2 "16.5,23.4!")
    (:a2-or "23.4,16.5!")
    (t (if (listp formato)
           (format nil "~A,~A!" (first formato) (second formato))
           (error 'formato-sconosciuto :formato formato)))))

(defun risolvi-dimensioni (&key carta size)
  "Risolve le dimensioni del foglio da :carta (keyword/lista in pollici) o :size (lista in pixel).
Restituisce una stringa \"w,h!\" compatibile con Graphviz, o NIL se nessun parametro è fornito.
Se entrambi sono forniti, ha la precedenza :size."
  (cond
		(size
		 (let ((w-px (first size))
					 (h-px (second size)))
			 (format nil "~A,~A!" (/ w-px 72.0) (/ h-px 72.0))))
		(carta
		 (risolvi-formato-carta carta))
		(t nil)))

(defun calcola-spaziatura (num-nodi &optional (fattore-scala 4.0))
  "Calcola nodesep e ranksep adattivi in base al numero di nodi."
  (let* ((n (max 1.0 (float num-nodi)))
         (spaziatura (/ fattore-scala (sqrt n)))
         (min-s 0.2))
    (list (max min-s spaziatura)
					(max min-s (* spaziatura 1.3)))))

(defun calcola-gerarchia (centro-id relazioni)
  "Calcola la distanza (livello) di ogni nodo dal centro tramite BFS."
  (let ((distanze (make-hash-table :test 'equal))
        (coda (list (cons centro-id 0))))
    (setf (gethash centro-id distanze) 0)
    (loop while coda
          for (att-id . d) = (pop coda)
          do (dolist (rel relazioni)
               (when (string= (first rel) att-id)
                 (let ((dest (second rel)))
                   (unless (gethash dest distanze)
                     (setf (gethash dest distanze) (1+ d))
                     (setf coda (nconc coda (list (cons dest (1+ d))))))))))
    distanze))

(define-condition dsl-malformato (error)
  ((ramo :initarg :ramo :reader dsl-ramo))
  (:report (lambda (c s)
             (format s "cl-obelisk: ramo DSL non valido: ~S" (dsl-ramo c))))
  (:documentation "Segnala un ramo DSL privo di etichetta o con etichetta non stringa."))

(defun parse-smart-dsl (parent node-data &optional (current-cluster nil))
  "Parsa il DSL dichiarativo e restituisce una lista di relazioni (da a stile &key)."
  (cond
		((stringp node-data)
		 (list (list parent node-data :default :cluster current-cluster)))
		(t
		 (let* ((head (first node-data))
						(is-ponte (eq head :ponte))
						(is-container (eq head :contenitore))
						(stile (if (or is-container is-ponte) :default head))
						(label (second node-data))
						(children (cddr node-data))
						(next-cluster (if is-container label current-cluster)))

			 (if (and label (stringp label))
					 (let ((rel (unless (or is-ponte is-container)
												(list parent label stile :cluster next-cluster))))
						 (append (when rel (list rel))
										 (loop for child in children
													 when child
														 nconc (parse-smart-dsl (if is-container parent label) child next-cluster))))
					 (error 'dsl-malformato :ramo node-data))))))

(defun prepara-mappa (relazioni centro-id)
  "Crea le istanze NODO-MAPPA e il hash-table degli stili archi da una lista di relazioni."
  (let ((nodi-cache (make-hash-table :test 'equal))
        (edge-styles (make-hash-table :test 'equal)))
    (setf (gethash centro-id nodi-cache)
          (make-instance 'nodo-mappa :id centro-id :centro-p t))
    (dolist (rel relazioni)
      (destructuring-bind (da-id a-id stile-arco &key cluster (constraint t) &allow-other-keys) rel
			  (let ((nodo-da (or (gethash da-id nodi-cache)
													 (setf (gethash da-id nodi-cache) (make-instance 'nodo-mappa :id da-id))))
							(nodo-a  (or (gethash a-id nodi-cache)
													 (setf (gethash a-id nodi-cache) (make-instance 'nodo-mappa :id a-id)))))
			    (unless (nodo-cluster nodo-a) (setf (nodo-cluster nodo-a) cluster))
			    (pushnew nodo-a (nodo-figli nodo-da))
			    (setf (gethash (cons da-id a-id) edge-styles) (list stile-arco :constraint constraint)))))
    (values (loop for v being the hash-values of nodi-cache collect v) edge-styles)))

(defun normalizza-tipo-flowchart (tipo)
  "Normalizza il tipo del nodo flowchart, accettando varianti con/senza accenti."
  (case tipo
    ((:inizio-fine)                  :inizio-fine)
    ((:modalità-di-interazione
      :modalita-di-interazione)      :modalità-di-interazione)
    ((:elaborazione)                 :elaborazione)
    ((:condizione)                   :condizione)
    (t                               tipo)))

(defun parse-flowchart-dsl (parent node-data tipo-padre)
  "Parsa il DSL flowchart e restituisce una lista di relazioni con tipo nodo."
  (cond
		((stringp node-data)
		 (list (list parent node-data :default :tipo tipo-padre)))
		(t
		 (let* ((head (first node-data))
						(label (second node-data))
						(children (cddr node-data))
						(tipo (normalizza-tipo-flowchart head)))
			 (if (and label (stringp label))
					 (let ((rel (list parent label :default :tipo tipo)))
						 (append (list rel)
										 (loop for child in children
													 when child
														 nconc (parse-flowchart-dsl label child tipo))))
					 (error 'dsl-malformato :ramo node-data))))))

(defun prepara-mappa-flowchart (relazioni centro-id)
  "Crea le istanze NODO-MAPPA con tipo-flowchart da una lista di relazioni flowchart."
  (let ((nodi-cache (make-hash-table :test 'equal))
        (edge-styles (make-hash-table :test 'equal)))
    (setf (gethash centro-id nodi-cache)
          (make-instance 'nodo-mappa :id centro-id :centro-p t :tipo :inizio-fine))
    (dolist (rel relazioni)
      (destructuring-bind (da-id a-id stile-arco &key tipo (constraint t) &allow-other-keys) rel
			  (let ((nodo-da (or (gethash da-id nodi-cache)
													 (setf (gethash da-id nodi-cache) (make-instance 'nodo-mappa :id da-id))))
							(nodo-a  (or (gethash a-id nodi-cache)
													 (setf (gethash a-id nodi-cache)
																 (make-instance 'nodo-mappa :id a-id :tipo tipo)))))
			    (pushnew nodo-a (nodo-figli nodo-da))
			    (setf (gethash (cons da-id a-id) edge-styles) (list stile-arco :constraint constraint)))))
    (values (loop for v being the hash-values of nodi-cache collect v) edge-styles)))

(defun graphviz-installed-p ()
  "Ritorna T se il comando 'dot' di Graphviz è disponibile nel PATH."
  (handler-case
      (let ((exit-code
							(nth-value 2 (uiop:run-program '("dot" "-V")
																						 :output nil
																						 :error-output nil
																						 :ignore-error-status t))))
        (zerop exit-code))
    (error () nil)))
