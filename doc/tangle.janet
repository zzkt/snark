# -*- mode: janet; -*-
# doc/tangle: build examples.janet from src blocks in the docs

(def dir "doc/examples")
(def out "doc/examples.janet")

(def emacs (or (os/getenv "EMACS") "emacs"))

(def status
  (os/execute [emacs "--batch" "-Q" "-l" "doc/tangle-docs.el"] :p))

(unless (zero? status)
  (error (string "emacs tangle failed (exit " status ")")))

(unless (and (os/stat dir) (os/stat out))
  (error (string "tangle did not write " out)))

(def n
  (length (filter |(string/has-suffix? ".janet" $0)
                  (map string (os/dir dir)))))

(print (string "tangled " n " files into " out))
