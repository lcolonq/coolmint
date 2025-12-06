;;; upload --- description -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(defun advent/upload-puzzle (idx part bodypath gen check)
  "Upload the puzzle at DESCPATH, GEN, and CHECK to key IDX part PART."
  (let ( (base (format "advent:2025:%s:part%s:" idx part))
         (body (f-read-text bodypath)))
    (w/db-set (s-concat base "body") body)
    (w/db-set (s-concat base "generator") gen)
    (w/db-set (s-concat base "checker") check)))

(defun advent/upload-puzzle1 ()
  (advent/upload-puzzle 1 1 "part1body.html"
    (s-concat
      "(lambda (tid)"
      (f-read-text "vm.scm")
      (f-read-text "part1generator.scm")
      ")")
    (s-concat
      "(lambda (actual expected)"
      (f-read-text "vm.scm")
      (f-read-text "part1checker.scm")
      ")"))
  (advent/upload-puzzle 1 2 "part2body.html"
    (s-concat
      "(lambda (tid)"
      (f-read-text "vm.scm")
      (f-read-text "part2generator.scm")
      ")")
    (s-concat
      "(lambda (actual expected)"
      (f-read-text "vm.scm")
      (f-read-text "part2checker.scm")
      ")")))

(advent/upload-puzzle1)

(provide 'upload)
;;; upload.el ends here
