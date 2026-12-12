(in-package #:surgeon)

;;;; -- Top-Level Source Forms --

(defclass source-form ()
  ((form
    :initarg       :form
    :reader        source-form-form
    :documentation "The parsed top-level form.")
   (start
    :initarg       :start
    :reader        source-form-start
    :type          (integer 0)
    :documentation "The character offset at which the form begins.")
   (end
    :initarg       :end
    :reader        source-form-end
    :type          (integer 0)
    :documentation "The character offset immediately after the form."))
  (:documentation "One parsed top-level form and its exact source span."))

(-> source-read-forms (string &key (:package package)) list)
(defun source-read-forms (source &key (package *package*))
  "Return every top-level form of SOURCE as a SOURCE-FORM, read in PACKAGE.

Skip comments, inactive branches and active feature prefixes, so each span
covers just the form to replace. Read-time evaluation is off."
  (let ((stream      (make-string-input-stream source))
        (position    0)
        (forms       nil)
        (*read-eval* nil)
        (*package*   package))
    (loop
      (setf position (source--active-form-start source stream position))
      (when (>= position (length source))
        (return (nreverse forms)))
      (file-position stream position)
      (let ((form (read-preserving-whitespace stream t nil))
            (end  (file-position stream)))
        (push (make-instance 'source-form :form form :start position :end end) forms)
        (setf position end)))))

(-> source--active-form-start (string stream (integer 0)) (integer 0))
(defun source--active-form-start (source stream start)
  "Return the offset after top-level feature guards and suppressed forms."
  (loop for position = (source--next-form-start source start)
        unless (and (< (1+ position) (length source))
                    (char= (char source position) #\#)
                    (find (char source (1+ position)) "+-"))
          return position
        do (file-position stream (+ position 2))
           (let ((feature  (let ((*package* (find-package '#:keyword)))
                             (read-preserving-whitespace stream)))
                 (positive (char= (char source (1+ position)) #\+)))
             (unless (eq positive (not (null (sb-int:featurep feature))))
               (let ((*read-suppress* t))
                 (read-preserving-whitespace stream))))
           (setf start (file-position stream))))

(defstruct source-definition
  "One definition with its full parsed form, origin, and exact source."
  (pathname nil :read-only t)
  (form nil :read-only t)
  (text "" :type string :read-only t))

(-> source-definition-name (source-definition) t)
(defun source-definition-name (definition)
  "Return DEFINITION's original name, including any SETF designator."
  (second (source-form-form (source-definition-form definition))))

(-> source-definition-key (source-definition) string)
(defun source-definition-key (definition)
  "Return the key of DEFINITION, retaining its qualifiers and specializers."
  (definition-key (source-form-form (source-definition-form definition))))

(-> source-definition-index (list &key (:package package) (:name t)) hash-table)
(defun source-definition-index (pathnames &key (package *package*) (name nil name-p))
  "Index definitions in PATHNAMES by EQUAL name, optionally retaining only NAME.

Each name's records are ordered by pathname namestring, then by source position.
Use the caller's PACKAGE and dynamic definition operators. Reader and file
errors propagate without returning a partial index."
  (let ((index (make-hash-table :test #'equal)))
    (dolist (pathname (stable-sort (copy-list pathnames) #'string< :key #'namestring))
      (let ((source (uiop:read-file-string pathname)))
        (dolist (source-form (source-read-forms source :package package))
          (let ((form (source-form-form source-form)))
            (when (and (definition-form-p form)
                       (or (not name-p) (equal name (second form))))
              (push (make-source-definition :pathname pathname
                                            :form     source-form
                                            :text     (subseq source (source-form-start source-form)
                                                              (source-form-end source-form)))
                    (gethash (second form) index)))))))
    (maphash (lambda (name definitions)
               (setf (gethash name index) (nreverse definitions)))
             index)
    index))

(-> source-forms-equal-p ((or null string) (or null string) function) boolean)
(defun source-forms-equal-p (first-source second-source reader)
  "Compare optional sources using READER, falling back to exact text on a read error."
  (cond
    ((and (null first-source) (null second-source))
     t)
    ((or (null first-source) (null second-source))
     nil)
    (t
     (handler-case
         (equal (funcall reader first-source) (funcall reader second-source))
       (error ()
         (string= first-source second-source))))))

(-> source-definition-match-p (source-form list) boolean)
(defun source-definition-match-p (source-form definition)
  "Return true when SOURCE-FORM is a definition with DEFINITION's signature."
  (let ((form (source-form-form source-form)))
    (and (definition-form-p form)
         (equal (definition-signature form) (definition-signature definition)))))

(-> source-find-definition (pathname list &key (:package package)) (values source-form string))
(defun source-find-definition (pathname definition &key (package *package*))
  "Return the top-level form of PATHNAME matching DEFINITION, and the file's text.

The file is read in PACKAGE. A file without a match signals DEFINITION-NOT-FOUND."
  (let* ((source (uiop:read-file-string pathname))
         (match  (find-if (lambda (source-form)
                            (source-definition-match-p source-form definition))
                          (source-read-forms source :package package))))
    (unless match
      (error 'definition-not-found
             :pathname   pathname
             :definition definition
             :message    (format nil "No matching definition exists in ~A." pathname)))
    (values match source)))

(-> source-replace-definition (pathname string &key (:package package)) (values string string))
(defun source-replace-definition (pathname definition-source &key (package *package*))
  "Replace the definition in PATHNAME matching DEFINITION-SOURCE with that source text.

DEFINITION-SOURCE must hold exactly one supported definition; anything else
signals DEFINITION-UNSUPPORTED. Everything outside the replaced span, comments
included, is preserved byte for byte, and the file is replaced atomically.
Return the updated file text and the source text of the replaced definition."
  (let ((definition (read-one-form definition-source :read-eval nil :package package)))
    (unless (definition-form-p definition)
      (error 'definition-unsupported
             :form    definition
             :message "The source is not a supported complete definition."))
    (multiple-value-bind (match source) (source-find-definition pathname definition
                                                                :package package)
      (let ((previous (subseq source (source-form-start match) (source-form-end match)))
            (updated  (concatenate 'string
                                   (subseq source 0 (source-form-start match))
                                   definition-source
                                   (subseq source (source-form-end match)))))
        (ls-compat.files:publish-file pathname updated)
        (values updated previous)))))

(-> source--skip-block-comment (string (integer 0)) (integer 0))
(defun source--skip-block-comment (source start)
  "Return the first offset after the nested block comment opening at START."
  (let ((position (+ start 2))
        (depth    1)
        (length   (length source)))
    (loop while (and (< position length) (plusp depth))
          do (cond
               ((and (< (1+ position) length)
                     (char= (char source position) #\#)
                     (char= (char source (1+ position)) #\|))
                (incf depth)
                (incf position 2))
               ((and (< (1+ position) length)
                     (char= (char source position) #\|)
                     (char= (char source (1+ position)) #\#))
                (decf depth)
                (incf position 2))
               (t
                (incf position))))
    (when (plusp depth)
      (error 'surgeon-error :message "Unterminated block comment in source."))
    position))

(-> source--next-form-start (string (integer 0)) (integer 0))
(defun source--next-form-start (source start)
  "Return the offset of the next form in SOURCE at or after START, skipping comments."
  (let ((position start)
        (length   (length source)))
    (loop
      (loop while (and (< position length)
                       (find (char source position)
                             '(#\Space #\Tab #\Newline #\Return #\Page)))
            do (incf position))
      (cond
        ((and (< position length) (char= (char source position) #\;))
         (let ((newline (position #\Newline source :start position)))
           (setf position (if newline (1+ newline) length))))
        ((and (< (1+ position) length)
              (char= (char source position) #\#)
              (char= (char source (1+ position)) #\|))
         (setf position (source--skip-block-comment source position)))
        (t
         (return position))))))
