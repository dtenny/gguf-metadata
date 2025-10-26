(in-package :cl-user)

(defpackage :gguf-metadata
  (:use :cl)
  (:export
   #:read-gguf-metadata
   #:report-gguf-metadata)

  (:documentation
   "Simple tool to read metadata from gguf v3 model files."))

