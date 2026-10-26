;;; xref_rst_tests.el --- Testing -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; See: `xref_rst_tests.py' for launching this script.

(require 'ert)

;;; Code:

(defvar xref-rst-tests-basedir
  (concat (file-name-directory (or load-file-name buffer-file-name)) "..")
  "Base directory for xref-rst tests.")
(add-to-list 'load-path xref-rst-tests-basedir)
(require 'xref-rst)

;; ---------------------------------------------------------------------------
;; Internal Functions/Macros

(defvar xref-rst-tests--root nil
  "The root directory of the tree created by `xref-rst-tests-with-project-tree'.")

(defun xref-rst-tests--with-project-tree-impl (tree body-fn)
  "Implement `xref-rst-tests-with-project-tree' for TREE & BODY-FN."
  (let ((xref-rst-tests--root (file-name-as-directory (make-temp-file "xref-rst-tests-" t)))
        ;; Ensure only "conf.py" defines the project root,
        ;; otherwise a temporary directory within a VC checkout would have a root.
        (vc-handled-backends nil)
        ;; The tree is UTF-8 (as `xref-rst' assumes), otherwise the locale's encoding is used.
        ;; Write line endings as-is, otherwise MS-Windows would write CRLF.
        (coding-system-for-read 'utf-8)
        (coding-system-for-write 'utf-8-unix)
        (cursor nil))
    (unwind-protect
        (progn
          (pcase-dolist (`(,path ,text) tree)
            (let ((file (expand-file-name path xref-rst-tests--root))
                  (pos (string-search "|" text)))
              (when pos
                (when cursor
                  (error "Multiple \"|\" cursor markers"))
                (setq cursor (cons file (1+ pos)))
                (setq text (concat (substring text 0 pos) (substring text (1+ pos)))))
              (make-directory (file-name-directory file) t)
              (with-temp-file file
                (insert text))))
          (unless cursor
            (error "Missing \"|\" cursor marker"))
          (with-current-buffer (find-file-noselect (car cursor))
            (goto-char (cdr cursor))
            (let ((inhibit-message t))
              (funcall body-fn))))
      ;; Jumping may visit other files in the tree.
      (dolist (buf (buffer-list))
        (let ((file (buffer-file-name buf)))
          (when (and file (file-in-directory-p file xref-rst-tests--root))
            (kill-buffer buf))))
      (delete-directory xref-rst-tests--root t))))

(defmacro xref-rst-tests-with-project-tree (tree &rest body)
  "Run BODY in a buffer visiting a file of TREE, created in a temporary directory.

TREE is a list of (PATH TEXT), PATH is relative to the root and TEXT
is evaluated. Exactly one TEXT must contain a \"|\" cursor marker,
BODY runs in its file with the cursor at the marker & may use
`xref-rst-tests--root'.
The directory & the buffers visiting its files are removed afterwards."
  (declare (indent 1))
  (let ((tree-items (mapcar (lambda (item) `(list ,@item)) tree)))
    `(xref-rst-tests--with-project-tree-impl (list ,@tree-items) (lambda () ,@body))))

(defconst xref-rst-tests--glossary
  ;; format-next-line: off
  (concat ".. glossary::\n"
          "\n"
          "   Alpha\n"
          "      Mentions Beta.\n"
          "\n"
          "   Beta\n"
          "   Bravo\n"
          "      Shared body.\n"
          "\n"
          "   Gamma : classifier\n"
          "      Definition.\n"
          "\n"
          "Text.\n"
          "   Delta\n")
  "A glossary for testing, followed by an indented line that isn't a term.")

(defmacro xref-rst-tests-should-error-with-message (form error-type expected-message)
  "Assert FORM signals an error of ERROR-TYPE with EXPECTED-MESSAGE."
  (declare (indent 1))
  (let ((err-sym (make-symbol "err")))
    `(let ((,err-sym (should-error ,form :type ,error-type)))
       (should (equal ,expected-message (error-message-string ,err-sym))))))

(defun xref-rst-tests--jumps-at-point (find-fn)
  "Call FIND-FN with the identifier at point, jumping to each result.
Return the (FILE LINE COLUMN) of each jump, FILE is relative to
`xref-rst-tests--root' and COLUMN counts characters."
  (let* ((result (list))
         (show-fn
          (lambda (fetcher _alist)
            (dolist (item (funcall fetcher))
              (xref-pop-to-location item)
              (push (list
                     (file-relative-name (buffer-file-name) xref-rst-tests--root)
                     (line-number-at-pos)
                     (- (point) (pos-bol)))
                    result))))
         (xref-show-definitions-function show-fn)
         (xref-show-xrefs-function show-fn))
    (xref-rst-mode)
    (funcall find-fn (xref-backend-identifier-at-point 'xref-rst))
    (nreverse result)))

(defun xref-rst-tests-definitions-at-point ()
  "Jump to each definition of the identifier at point.
See `xref-rst-tests--jumps-at-point' for the return value."
  (xref-rst-tests--jumps-at-point #'xref-find-definitions))

(defun xref-rst-tests-references-at-point ()
  "Jump to each reference to the identifier at point.
See `xref-rst-tests--jumps-at-point' for the return value."
  (xref-rst-tests--jumps-at-point #'xref-find-references))

(defun xref-rst-tests-definitions (text)
  "Jump to each definition in TEXT, with the cursor at the \"|\" character.
TEXT is written to \"doc.rst\".
See `xref-rst-tests-definitions-at-point' for the return value."
  (xref-rst-tests-with-project-tree (("doc.rst" text))
    (xref-rst-tests-definitions-at-point)))

(defun xref-rst-tests-identifier (text)
  "Return the identifier in TEXT, with the cursor at the \"|\" character."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (substring-no-properties (xref-backend-identifier-at-point 'xref-rst))))


;; ---------------------------------------------------------------------------
;; Hyperlink Reference Tests

(ert-deftest hyperlink-ref-to-title ()
  "Check a reference finds the section title."
  (should
   (equal
    (list (list "doc.rst" 1 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "Title\n"
             "=====\n"
             "\n"
             "See `|Title`_.\n")))))

(ert-deftest hyperlink-ref-to-title-missing ()
  "Check a reference to a missing title finds nothing."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-definitions
       ;; format-next-line: off
       (concat "Title\n"
               "=====\n"
               "\n"
               "See `|Other`_.\n"))
    'user-error
    "No definitions found for: `Other`_"))

(ert-deftest hyperlink-ref-name-normalized ()
  "Check a reference finds a title differing in case & white-space."
  (should
   (equal
    (list (list "doc.rst" 1 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "Some Title\n"
             "==========\n"
             "\n"
             "See `|some   TITLE`_.\n")))))

(ert-deftest hyperlink-ref-wrapped ()
  "Check a reference wrapping onto the next line finds the title."
  (should
   (equal
    (list (list "doc.rst" 1 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "Some Title\n"
             "==========\n"
             "\n"
             "See `|Some\n"
             "Title`_.\n")))))

(ert-deftest hyperlink-ref-embedded-alias ()
  "Check a reference with an embedded alias finds the target."
  (should
   (equal
    (list (list "doc.rst" 1 4))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat ".. _target:\n"
             "\n"
             "See `|Text <target_>`_.\n")))))

(ert-deftest hyperlink-ref-embedded-uri-rejected ()
  "Check a reference with an embedded URI has no definition."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-definitions "See `|Text <https://x>`_.\n")
    'user-error
    "Embedded URI \"https://x\" has no definition"))

(ert-deftest hyperlink-ref-anonymous-rejected ()
  "Check an anonymous reference isn't looked up."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-definitions
       ;; format-next-line: off
       (concat "Text\n"
               "====\n"
               "\n"
               "See `|Text`__.\n"))
    'user-error
    "RST-reference: not over an RST role or filename at the cursor"))


;; ---------------------------------------------------------------------------
;; Explicit Target Tests

(ert-deftest target-plain ()
  "Check a reference finds an explicit target."
  (should
   (equal
    (list (list "doc.rst" 1 4))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat ".. _Name:\n"
             "\n"
             "See `|Name`_.\n")))))

(ert-deftest target-quoted ()
  "Check a reference finds a back-quoted target containing a colon."
  (should
   (equal
    (list (list "doc.rst" 1 5))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat ".. _`Name: x`:\n"
             "\n"
             "See `|Name: x`_.\n")))))

(ert-deftest target-escaped-colon ()
  "Check a reference finds a target with an escaped colon."
  (should
   (equal
    (list (list "doc.rst" 1 4))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat ".. _a\\:b:\n"
             "\n"
             "See `|a:b`_.\n")))))

(ert-deftest target-before-title ()
  "Check a reference finds a target before a title of the same name."
  (should
   (equal
    (list (list "doc.rst" 4 4) (list "doc.rst" 1 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "Name\n"
             "====\n"
             "\n"
             ".. _Name:\n"
             "\n"
             "See `|Name`_.\n")))))


;; ---------------------------------------------------------------------------
;; Section Title Tests

(ert-deftest title-overlined ()
  "Check a reference finds an over-lined title."
  (should
   (equal
    (list (list "doc.rst" 2 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "=====\n"
             "Title\n"
             "=====\n"
             "\n"
             "See `|Title`_.\n")))))

(ert-deftest title-overlined-indented ()
  "Check a reference finds an indented over-lined title."
  (should
   (equal
    (list (list "doc.rst" 2 1))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "=======\n"
             " Title\n"
             "=======\n"
             "\n"
             "See `|Title`_.\n")))))

(ert-deftest title-overlined-indented-tab ()
  "Check a reference finds an over-lined title indented with a tab."
  (should
   (equal
    (list (list "doc.rst" 2 1))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "=======\n"
             "\tTitle\n"
             "=======\n"
             "\n"
             "See `|Title`_.\n")))))

(ert-deftest title-after-title ()
  "Check a reference finds a title directly after another title."
  (should
   (equal
    (list (list "doc.rst" 3 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "Chapter\n"
             "=======\n"
             "Section\n"
             "-------\n"
             "\n"
             "See `|Section`_.\n")))))

(ert-deftest title-after-paragraph-rejected ()
  "Check an underline after a paragraph line isn't a title."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-definitions
       ;; format-next-line: off
       (concat "Some text.\n"
               "Not a title\n"
               "-----------\n"
               "\n"
               "See `|Not a title`_.\n"))
    'user-error
    "No definitions found for: `Not a title`_"))

(ert-deftest title-short-underline-rejected ()
  "Check a short underline (shorter than the title) isn't a title."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-definitions
       ;; format-next-line: off
       (concat "Long title\n"
               "---\n"
               "\n"
               "See `|Long title`_.\n"))
    'user-error
    "No definitions found for: `Long title`_"))

(ert-deftest title-markup-emphasis ()
  "Check a reference finds a title, ignoring its emphasis."
  (should
   (equal
    (list (list "doc.rst" 1 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "*foo* bar\n"
             "=========\n"
             "\n"
             "See `|foo bar`_.\n")))))

(ert-deftest title-markup-escaped-asterisks ()
  "Check a reference finds a title, keeping its escaped asterisks."
  (should
   (equal
    (list (list "doc.rst" 1 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "Use \\*foo\\* here\n"
             "================\n"
             "\n"
             "See `|Use *foo* here`_.\n")))))

(ert-deftest title-markup-literal ()
  "Check a reference finds a title, keeping its inline literal."
  (should
   (equal
    (list (list "doc.rst" 1 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "``*a*`` c\n"
             "=========\n"
             "\n"
             "See `|*a* c`_.\n")))))

(ert-deftest title-markup-undelimited ()
  "Check a reference finds a title, keeping asterisks that aren't delimited as emphasis."
  (should
   (equal
    (list (list "doc.rst" 1 0))
    (xref-rst-tests-definitions
     ;; format-next-line: off
     (concat "2*3*4\n"
             "=====\n"
             "\n"
             "See `|2*3*4`_.\n")))))


;; ---------------------------------------------------------------------------
;; Project Tree Tests

(ert-deftest project-ref ()
  "Check a :ref: role finds a target in another file."
  (should
   (equal
    (list (list "sub/page.rst" 1 4))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :ref:`|target`.\n")
                                       ("sub/page.rst" ".. _target:\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-ref-titled ()
  "Check a :ref: role with a title finds the target."
  (should
   (equal
    (list (list "page.rst" 1 4))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :ref:`Text <|target>`.\n")
                                       ("page.rst" ".. _target:\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-ref-case-insensitive ()
  "Check a :ref: role finds a target differing in case (as Sphinx does)."
  (should
   (equal
    (list (list "page.rst" 1 4))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :ref:`|mytarget`.\n")
                                       ("page.rst" ".. _MyTarget:\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-ref-file-types ()
  "Check a :ref: role only searches visible files with RST extensions."
  (should
   (equal
    (list (list "page.txt" 1 4))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :ref:`|target`.\n")
                                       ("page.txt" ".. _target:\n")
                                       ("page.md" ".. _target:\n")
                                       (".page.rst" ".. _target:\n")
                                       (".hidden/page.rst" ".. _target:\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-ref-multiple ()
  "Check a :ref: role finds targets in multiple files, in file & line order."
  (should
   (equal
    (list (list "page1.rst" 1 4) (list "page1.rst" 3 4) (list "page2.rst" 2 4))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :ref:`|target`.\n")
                                       ("page1.rst" ".. _target:\n\n.. _target:\n")
                                       ("page2.rst" "\n.. _target:\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-ref-indented ()
  "Check a :ref: role finds a target within a directive, with punctuation in its name."
  (should
   (equal
    (list (list "page.rst" 3 7))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :ref:`|a-b.c`.\n")
                                       ;; format-next-line: off
                                       ("page.rst" (concat ".. note::\n"
                                                           "\n"
                                                           "   .. _a-b.c:\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-ref-no-root ()
  "Check a :ref: role outside of a project fails."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("index.rst" "See :ref:`|target`.\n")
                                         ("page.rst" ".. _target:\n"))
        (xref-rst-tests-definitions-at-point))
    'user-error
    "RST-reference: unable to find project root"))

(ert-deftest project-unknown-role-rejected ()
  "Check an unsupported role finds nothing."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("conf.py" "") ("index.rst" "See :class:`|Foo`.\n"))
        (xref-rst-tests-definitions-at-point))
    'user-error
    "No definitions found for: :class:`Foo`"))

(ert-deftest project-term ()
  "Check a :term: role finds a glossary term in another file."
  (should
   (equal
    (list (list "glossary.rst" 3 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :term:`|Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   Term\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-term-non-ascii ()
  "Check a :term: role finds a non-ASCII glossary term."
  (should
   (equal
    (list (list "glossary.rst" 3 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :term:`|Café`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   Café\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-doc-relative ()
  "Check a :doc: role finds a document relative to the current directory."
  (should
   (equal
    (list (list "sub/page.rst" 1 0))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "")
                                       ("sub/index.rst" "See :doc:`|page`.\n")
                                       ("sub/page.rst" ""))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-doc-absolute ()
  "Check a :doc: role finds a document relative to the project root."
  (should
   (equal
    (list (list "page.rst" 1 0))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "")
                                       ("sub/index.rst" "See :doc:`|/page`.\n")
                                       ("sub/page.rst" ""))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-doc-name-prefix ()
  "Check a :doc: role doesn't find a document whose name begins with the name."
  (should
   (equal
    (list (list "page.rst" 1 0))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :doc:`|page`.\n")
                                       ;; Sorts before "page.rst".
                                       ("page-two.rst" "") ("page.rst" ""))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-doc-extension-case ()
  "Check a :doc: role finds a document with an upper-case extension."
  (should
   (equal
    (list (list "page.RST" 1 0))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :doc:`|page`.\n")
                                       ("page.RST" ""))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-doc-missing-rejected ()
  "Check a :doc: role to a missing document fails, ignoring a longer name."
  (xref-rst-tests-with-project-tree (("conf.py" "")
                                     ("index.rst" "See :doc:`|page`.\n")
                                     ("page-two.rst" ""))
    (xref-rst-tests-should-error-with-message
        (xref-rst-tests-definitions-at-point)
      'user-error
      (format "Could not find a file: \"%spage\" with extensions matching (\".rst\" \".txt\")"
              xref-rst-tests--root))))

(ert-deftest project-doc-missing-directory-rejected ()
  "Check a :doc: role to a document in a missing directory fails."
  (xref-rst-tests-with-project-tree (("conf.py" "") ("index.rst" "See :doc:`|missing/page`.\n"))
    (xref-rst-tests-should-error-with-message
        (xref-rst-tests-definitions-at-point)
      'user-error
      (format (concat
               "Could not find a file: \"%smissing/page\" "
               "with extensions matching (\".rst\" \".txt\")")
              xref-rst-tests--root))))

(ert-deftest project-file-path ()
  "Check a file path (as used by a table of contents) finds the file without a project."
  (should
   (equal
    (list (list "sub/page.rst" 1 0))
    (xref-rst-tests-with-project-tree (("sub/page.rst" "")
                                       ;; format-next-line: off
                                       ("index.rst" (concat ".. toctree::\n"
                                                            "\n"
                                                            "   |sub/page.rst\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-file-path-titled ()
  "Check a titled file path finds the file without a project."
  (should
   (equal
    (list (list "sub/page.rst" 1 0))
    (xref-rst-tests-with-project-tree (("sub/page.rst" "")
                                       ;; format-next-line: off
                                       ("index.rst" (concat ".. toctree::\n"
                                                            "\n"
                                                            "   |Page <sub/page.rst>\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest project-file-path-directory-rejected ()
  "Check a directory isn't used as a file path."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("sub/page.rst" "") ("index.rst" "   |sub\n"))
        (xref-rst-tests-definitions-at-point))
    'user-error
    "RST-reference: not over an RST role or filename at the cursor"))

(ert-deftest project-file-path-blank-rejected ()
  "Check a blank line isn't used as a file path (the current directory)."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("index.rst" "Text.\n|\nText.\n"))
        (xref-rst-tests-definitions-at-point))
    'user-error
    "RST-reference: not over an RST role or filename at the cursor"))

(ert-deftest project-hyperlink-ref-other-file-ignored ()
  "Check a hyperlink reference doesn't find a title in another file."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("conf.py" "")
                                         ("index.rst" "See `|Title`_.\n")
                                         ;; format-next-line: off
                                         ("page.rst" (concat "Title\n"
                                                             "=====\n")))
        (xref-rst-tests-definitions-at-point))
    'user-error
    "No definitions found for: `Title`_"))

(ert-deftest project-buffer-no-file-rejected ()
  "Check a lookup in a buffer without a file fails."
  (with-temp-buffer
    (insert "See :ref:`target`.\n")
    (search-backward "target")
    (xref-rst-tests-should-error-with-message
        (xref-rst-tests-definitions-at-point)
      'user-error
      "RST-reference: current buffer has no path, exiting!")))


;; ---------------------------------------------------------------------------
;; Glossary Tests

(ert-deftest glossary-term-later ()
  "Check a :term: role finds a term after another term."
  (should
   (equal
    (list (list "glossary.rst" 6 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("glossary.rst" xref-rst-tests--glossary)
                                       ("index.rst" "See :term:`|Beta`.\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-term-synonym ()
  "Check a :term: role finds a term sharing a definition with another term."
  (should
   (equal
    (list (list "glossary.rst" 7 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("glossary.rst" xref-rst-tests--glossary)
                                       ("index.rst" "See :term:`|Bravo`.\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-term-classifier ()
  "Check a :term: role finds a term with a classifier."
  (should
   (equal
    (list (list "glossary.rst" 10 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("glossary.rst" xref-rst-tests--glossary)
                                       ("index.rst" "See :term:`|Gamma`.\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-term-titled ()
  "Check a :term: role with a title finds the term."
  (should
   (equal
    (list (list "glossary.rst" 6 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("glossary.rst" xref-rst-tests--glossary)
                                       ("index.rst" "See :term:`Text <|Beta>`.\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-term-case-insensitive ()
  "Check a :term: role finds a term differing in case."
  (should
   (equal
    (list (list "glossary.rst" 6 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("glossary.rst" xref-rst-tests--glossary)
                                       ("index.rst" "See :term:`|beta`.\n"))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-body-rejected ()
  "Check a definition isn't a term."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("conf.py" "")
                                         ("glossary.rst" xref-rst-tests--glossary)
                                         ("index.rst" "See :term:`|Shared body.`.\n"))
        (xref-rst-tests-definitions-at-point))
    'user-error
    "No definitions found for: :term:`Shared body.`"))

(ert-deftest glossary-after-rejected ()
  "Check an indented line after the glossary isn't a term."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("conf.py" "")
                                         ("glossary.rst" xref-rst-tests--glossary)
                                         ("index.rst" "See :term:`|Delta`.\n"))
        (xref-rst-tests-definitions-at-point))
    'user-error
    "No definitions found for: :term:`Delta`"))

(ert-deftest glossary-indented ()
  "Check a :term: role finds a term in a glossary within another directive."
  (should
   (equal
    (list (list "glossary.rst" 5 6))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :term:`|Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. note::\n"
                                                               "\n"
                                                               "   .. glossary::\n"
                                                               "\n"
                                                               "      Term\n"
                                                               "         Definition.\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-after-glossary ()
  "Check a :term: role finds a term in a glossary directly after another glossary."
  (should
   (equal
    (list (list "glossary.rst" 8 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :term:`|Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   Other\n"
                                                               "      Definition.\n"
                                                               "\n"
                                                               ".. glossary::\n"
                                                               "\n"
                                                               "   Term\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-options ()
  "Check a :term: role finds a term in a glossary with options."
  (should
   (equal
    (list (list "glossary.rst" 4 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :term:`|Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "   :sorted:\n"
                                                               "\n"
                                                               "   Term\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-tab-indent ()
  "Check a :term: role finds a term in a glossary indented with tabs."
  (should
   (equal
    (list (list "glossary.rst" 3 1))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" "See :term:`|Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "\tTerm\n"
                                                               "\t\tDefinition.\n")))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-multiple ()
  "Check a :term: role finds terms in multiple files, in file order."
  (should
   (equal
    (list (list "glossary.rst" 6 3) (list "other.rst" 6 3))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("glossary.rst" xref-rst-tests--glossary)
                                       ("index.rst" "See :term:`|Beta`.\n")
                                       ("other.rst" xref-rst-tests--glossary))
      (xref-rst-tests-definitions-at-point)))))

(ert-deftest glossary-crlf ()
  "Check a :term: role finds terms in a glossary with CRLF line endings (as on MS-Windows)."
  (should
   (equal
    (list (list "glossary.rst" 6 3))
    (let ((xref-rst--coding-system-for-read 'raw-text))
      (xref-rst-tests-with-project-tree (("conf.py" "")
                                         ("index.rst" "See :term:`|Beta`.\n")
                                         ("glossary.rst"
                                          (string-replace "\n" "\r\n" xref-rst-tests--glossary)))
        (xref-rst-tests-definitions-at-point))))))

(ert-deftest glossary-case-fold-search-disabled ()
  "Check a :term: role finds a term differing in case, without `case-fold-search'."
  (should
   (equal
    (list (list "glossary.rst" 6 3))
    (let ((case-fold-search nil))
      (xref-rst-tests-with-project-tree (("conf.py" "")
                                         ("glossary.rst" xref-rst-tests--glossary)
                                         ("index.rst" "See :term:`|beta`.\n"))
        (xref-rst-tests-definitions-at-point))))))


;; ---------------------------------------------------------------------------
;; Find References Tests

(ert-deftest references-ref ()
  "Check a target finds a :ref: role in another file."
  (should
   (equal
    (list (list "page.rst" 1 10))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" ".. _|target:\n")
                                       ("page.rst" "See :ref:`target`.\n"))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-ref-non-ascii ()
  "Check a target finds a :ref: role after non-ASCII text."
  (should
   (equal
    (list (list "page.rst" 1 11))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" ".. _|target:\n")
                                       ("page.rst" "Café :ref:`target`.\n"))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-ref-case-insensitive ()
  "Check a target finds a :ref: role differing in case (as Sphinx does)."
  (should
   (equal
    (list (list "page.rst" 1 10))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" ".. _|MyTarget:\n")
                                       ("page.rst" "See :ref:`mytarget`.\n"))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-ref-titled ()
  "Check a target finds a :ref: role with a title."
  (should
   (equal
    (list (list "page.rst" 1 10))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" ".. _|target:\n")
                                       ("page.rst" "See :ref:`Text <target>`.\n"))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-ref-multiple ()
  "Check a target finds :ref: roles in multiple files, in file & line order."
  (should
   (equal
    (list (list "page1.rst" 1 10) (list "page1.rst" 2 10) (list "page2.rst" 1 10))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("index.rst" ".. _|target:\n")
                                       ("page1.rst" "See :ref:`target`.\nSee :ref:`target`.\n")
                                       ("page2.rst" "See :ref:`target`.\n"))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-ref-missing-rejected ()
  "Check a target without any :ref: roles fails."
  (xref-rst-tests-with-project-tree (("conf.py" "") ("index.rst" ".. _|target:\n"))
    (xref-rst-tests-should-error-with-message
        (xref-rst-tests-references-at-point)
      'user-error
      (format (concat
               "RST-reference-usage: could not find any references to \"target\" "
               "under %S within 1 files!")
              xref-rst-tests--root))))

(ert-deftest references-ref-no-root ()
  "Check a target outside of a project fails."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("index.rst" ".. _|target:\n")
                                         ("page.rst" "See :ref:`target`.\n"))
        (xref-rst-tests-references-at-point))
    'user-error
    "RST-reference-usage: unable to find project root"))

(ert-deftest references-ref-crlf ()
  "Check a target finds a :ref: role in a file with CRLF line endings (as on MS-Windows)."
  (should
   (equal
    (list "See :ref:`target`.")
    (let ((xref-rst--coding-system-for-read 'raw-text))
      (xref-rst-tests-with-project-tree (("conf.py" "")
                                         ("index.rst" ".. _|target:\n")
                                         ("page.rst" "Text.\r\nSee :ref:`target`.\r\n"))
        (mapcar
         #'xref-item-summary
         (xref-backend-references 'xref-rst (xref-backend-identifier-at-point 'xref-rst))))))))

(ert-deftest references-term ()
  "Check a glossary term finds a :term: role in another file."
  (should
   (equal
    (list (list "page.rst" 1 11))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "See :term:`Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   |Term\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-term-non-ascii ()
  "Check a non-ASCII glossary term finds a :term: role."
  (should
   (equal
    (list (list "page.rst" 1 11))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "See :term:`Café`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   |Café\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-term-synonym ()
  "Check a glossary term finds a :term: role for a term sharing its definition."
  (should
   (equal
    (list (list "page.rst" 1 11))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "See :term:`Beta`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   Beta\n"
                                                               "   |Bravo\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-term-titled ()
  "Check a glossary term finds a :term: role with a title."
  (should
   (equal
    (list (list "page.rst" 1 11))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "See :term:`Text <Term>`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   |Term\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-term-longer-skipped ()
  "Check a glossary term doesn't find a :term: role for a longer term containing it."
  (should
   (equal
    (list (list "page.rst" 1 30))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "See :term:`Term Two` & :term:`Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   |Term\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-term-classifier ()
  "Check a glossary term with a classifier finds a :term: role."
  (should
   (equal
    (list (list "page.rst" 1 11))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "See :term:`Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   |Term : classifier\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-term-case-insensitive ()
  "Check a glossary term finds a :term: role differing in case."
  (should
   (equal
    (list (list "page.rst" 1 11))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page.rst" "See :term:`term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   |Term\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-term-multiple ()
  "Check a glossary term finds :term: roles in multiple files, in file & line order."
  (should
   (equal
    (list (list "page1.rst" 1 11) (list "page1.rst" 2 11) (list "page2.rst" 1 11))
    (xref-rst-tests-with-project-tree (("conf.py" "")
                                       ("page1.rst" "See :term:`Term`.\nSee :term:`Term`.\n")
                                       ("page2.rst" "See :term:`Term`.\n")
                                       ;; format-next-line: off
                                       ("glossary.rst" (concat ".. glossary::\n"
                                                               "\n"
                                                               "   |Term\n"
                                                               "      Definition.\n")))
      (xref-rst-tests-references-at-point)))))

(ert-deftest references-term-case-fold-search-disabled ()
  "Check a glossary term finds a :term: role differing in case, without `case-fold-search'."
  (should
   (equal
    (list (list "page.rst" 1 11))
    (let ((case-fold-search nil))
      (xref-rst-tests-with-project-tree (("conf.py" "")
                                         ("page.rst" "See :term:`term`.\n")
                                         ;; format-next-line: off
                                         ("glossary.rst" (concat ".. glossary::\n"
                                                                 "\n"
                                                                 "   |Term\n"
                                                                 "      Definition.\n")))
        (xref-rst-tests-references-at-point))))))

(ert-deftest references-after-glossary-rejected ()
  "Check the line after a glossary isn't looked up as a term."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("conf.py" "")
                                         ;; format-next-line: off
                                         ("glossary.rst" (concat ".. glossary::\n"
                                                                 "\n"
                                                                 "   Term\n"
                                                                 "      Definition.\n"
                                                                 "|Text.\n")))
        (xref-rst-tests-references-at-point))
    'user-error
    "RST usage: unable to determine a reference type from \"Text.\""))

(ert-deftest references-undetermined-rejected ()
  "Check text that isn't a target or a glossary term isn't looked up."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("conf.py" "") ("index.rst" "Some |text.\n"))
        (xref-rst-tests-references-at-point))
    'user-error
    "RST usage: unable to determine a reference type from \"Some text.\""))

(ert-deftest references-undetermined-percent-rejected ()
  "Check the error for text containing a percent sign."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("conf.py" "") ("index.rst" "|100% done.\n"))
        (xref-rst-tests-references-at-point))
    'user-error
    "RST usage: unable to determine a reference type from \"100% done.\""))

(ert-deftest references-undetermined-role-rejected ()
  "Check the error for a role keeps its back-ticks."
  (xref-rst-tests-should-error-with-message
      (xref-rst-tests-with-project-tree (("conf.py" "") ("index.rst" "See :ref:`|target`.\n"))
        (xref-rst-tests-references-at-point))
    'user-error
    "RST usage: unable to determine a reference type from \":ref:`target`\""))


;; ---------------------------------------------------------------------------
;; Identifier at Point Tests

(ert-deftest identifier-role-second-on-line ()
  "Check the role at the cursor is used when a line has multiple roles."
  (should (equal ":ref:`b`" (xref-rst-tests-identifier "See :ref:`a` & :ref:`|b`.\n"))))

(ert-deftest identifier-role-name ()
  "Check the role is used with the cursor on its name."
  (should (equal ":ref:`a`" (xref-rst-tests-identifier "See :|ref:`a`.\n"))))

(ert-deftest identifier-role-titled ()
  "Check the whole role is used with the cursor on its target."
  (should (equal ":ref:`Text <a>`" (xref-rst-tests-identifier "See :ref:`Text <|a>`.\n"))))

(ert-deftest identifier-hyperlink-ref-second-on-line ()
  "Check the hyperlink reference at the cursor is used when a line has multiple references."
  (should (equal "`b`_" (xref-rst-tests-identifier "See `a`_ & `|b`_.\n"))))

(ert-deftest identifier-hyperlink-ref-wrapped ()
  "Check a hyperlink reference wrapping onto the next line is used as a whole."
  (should (equal "`Some\nTitle`_" (xref-rst-tests-identifier "See `Some\n|Title`_.\n"))))

(ert-deftest identifier-line-outside-reference ()
  "Check the line is used when the cursor isn't on a reference in the paragraph."
  (should (equal "Text." (xref-rst-tests-identifier "See `a`_.\n|Text.\n"))))

(ert-deftest identifier-line-trimmed ()
  "Check the line is used without surrounding white-space."
  (should (equal "sub/page.rst" (xref-rst-tests-identifier "   |sub/page.rst  \n"))))


;; ---------------------------------------------------------------------------
;; Internal Function Tests

(ert-deftest internal-normalize-ref-name ()
  "Check reference names are normalized for case & white-space."
  (pcase-dolist (`(,text ,expected)
                 (list
                  (list "Some   TITLE" "some title") (list " a\tb\n c " "a b c") (list "ÄB" "äb")))
    (should (equal expected (xref-rst--normalize-ref-name text)))))

(ert-deftest internal-unescape ()
  "Check backslash escapes are removed, including escaped white-space."
  (pcase-dolist (`(,text ,expected)
                 (list
                  (list "a\\:b" "a:b")
                  (list "a\\ b" "ab")
                  (list "a\\\\ b" "a\\ b")
                  (list "a\\\n   b" "ab")
                  (list "a\\\\" "a\\")))
    (should (equal expected (xref-rst--unescape text)))))

(ert-deftest internal-section-title-ref-name ()
  "Check emphasis, inline literals & escapes are removed from section titles."
  (pcase-dolist (`(,text ,expected)
                 (list
                  (list "*foo* bar" "foo bar")
                  (list "**foo** bar" "foo bar")
                  (list "\\*foo\\*" "*foo*")
                  (list "*a\\*b*" "a*b")
                  (list "``*a*`` c" "*a* c")
                  (list "``\\x``" "\\x")
                  (list "a * b" "a * b")
                  (list "* a*" "* a*")
                  ;; Not delimited (see: "Inline markup recognition rules").
                  (list "2*3*4" "2*3*4")
                  (list "a**b**" "a**b**")
                  (list "*a*b" "*a*b")
                  (list "``a``b" "``a``b")
                  ;; Delimited by punctuation.
                  (list "(*a*)." "(a).")
                  (list "“*a*”" "“a”")
                  (list "a—*b*" "a—b")))
    (should (equal expected (xref-rst--section-title-ref-name text)))))

(ert-deftest internal-maybe-char-regex ()
  "Check each character is optional, in order."
  (let ((regex (concat "\\`" (xref-rst--maybe-char-regex "\t ") "\\'")))
    (dolist (text (list "" "\t" " " "\t "))
      (should (string-match-p regex text)))
    (should-not (string-match-p regex " \t"))))

(provide 'xref_rst_tests)
;; Local Variables:
;; fill-column: 99
;; indent-tabs-mode: nil
;; End:
;;; xref_rst_tests.el ends here
