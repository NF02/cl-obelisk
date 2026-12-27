;;; cl-obelisk - Generatore di Mappe Concettuali con Smart-DSL
;;; Copyright (C) 2026 Nicola Ferru Aka NFVblog
;;; License: GPLv3

(defpackage :cl-obelisk
  (:use :cl)
  (:import-from :cl-obelisk.kernel
								#:nodo-mappa #:mappa-grafo #:graphviz-installed-p
								#:prepara-mappa #:parse-smart-dsl #:risolvi-formato-carta
								#:risolvi-dimensioni #:calcola-spaziatura #:string-replace-all #:render-lisp-math
								#:nodo-id #:nodo-id-sanitizzato #:nodo-figli #:nodo-tipo
								#:nodo-livello #:nodo-centro-p #:nodo-cluster #:calcola-gerarchia
								#:grafo-stile #:grafo-edge-styles #:grafo-clusters
								#:prepara-mappa-flowchart #:parse-flowchart-dsl
								#:dsl-malformato #:dsl-ramo #:formato-sconosciuto #:formato-valore)
  (:import-from :cl-obelisk.api
								#:genera-da-dsl #:genera-tikz-da-dsl #:esporta-mappa-tikz
								#:genera-flowchart)
  (:import-from :cl-obelisk.style
								#:flowchart-grafo)
  (:export #:nodo-mappa
					 #:mappa-grafo
					 #:genera-da-dsl
					 #:genera-flowchart
					 #:esporta-mappa-tikz
					 #:genera-tikz-da-dsl
					 #:graphviz-installed-p
					 #:prepara-mappa #:parse-smart-dsl #:risolvi-formato-carta
					 #:risolvi-dimensioni #:calcola-spaziatura #:string-replace-all #:render-lisp-math
					 #:nodo-id #:nodo-id-sanitizzato #:nodo-figli #:nodo-tipo
					 #:nodo-livello #:nodo-centro-p #:nodo-cluster #:calcola-gerarchia
					 #:grafo-stile #:grafo-edge-styles #:grafo-clusters
					 #:prepara-mappa-flowchart #:parse-flowchart-dsl
					 #:dsl-malformato #:dsl-ramo
					 #:flowchart-grafo)
  (:documentation "Generatore di Mappe Concettuali con Smart-DSL"))

(in-package :cl-obelisk)
