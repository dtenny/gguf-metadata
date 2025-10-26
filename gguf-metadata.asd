(in-package :cl-user)

(asdf:defsystem #:gguf-metadata
  :version "0.0.1"
  :license "MIT"
  :author "Dave Tenny"
  :description "Simple function to read GGuf V3 model metadata from a file"
  :serial t
  :components ((:file "package")
               (:file "gguf-metadata")))
