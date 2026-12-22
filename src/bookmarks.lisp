(in-package :ast-graph)

;;; Bookmarks with notes. They are in a file of the viewer's own, never in the project's,
;;; and stay when it is closed. The file is read as data.

(defun bookmarks-file () (merge-pathnames "bookmarks.sexp" (saved-profile-directory)))

(defstruct bookmark
  designator project ; how to open the project, and its name
  kind label package ; see DEFINITION-KEY
  file line          ; where it was when it was made
  (note "")
  date)

(defparameter *bookmark-keys*
  '(:designator :project :kind :label :package :file :line :note :date))

(defun bookmark-list (bookmark)
  (loop for key in *bookmark-keys*
        for reader in (list #'bookmark-designator #'bookmark-project #'bookmark-kind
                            #'bookmark-label #'bookmark-package #'bookmark-file
                            #'bookmark-line #'bookmark-note #'bookmark-date)
        append (list key (funcall reader bookmark))))

(defun list-bookmark (list)
  "The BOOKMARK in LIST, which was read from a file. Signals an error if it is none."
  (flet ((get-checked (key type)
           (let ((value (getf list key)))
             (unless (typep value type) (error "Not a bookmark"))
             value)))
    (make-bookmark :designator (get-checked :designator 'string)
                   :project (get-checked :project 'string)
                   :kind (get-checked :kind 'keyword) :label (get-checked :label 'string)
                   :package (get-checked :package 'string) :file (get-checked :file 'string)
                   :line (get-checked :line '(integer 1)) :note (get-checked :note 'string)
                   :date (get-checked :date 'string))))

(defun read-bookmarks ()
  "All bookmarks, latest first. Signals an error if the file has something else in it,
so that it is not written over."
  (let ((file (bookmarks-file)))
    (when (probe-file file)
      (handler-case
          (let ((data (read-result file)))
            (unless (eql 1 (getf data :cloud-view-bookmarks)) (error "Not bookmarks"))
            (mapcar #'list-bookmark (getf data :bookmarks)))
        (error () (error "~A has no bookmarks that this version can read"
                         (uiop:native-namestring file)))))))

(defun write-bookmarks (bookmarks)
  "Write to another file first, so that nothing is lost if that fails."
  (let* ((file (bookmarks-file))
         (partial (uiop:parse-native-namestring
                   (format nil "~A.partial" (uiop:native-namestring file)))))
    (ensure-directories-exist file)
    (with-open-file (out partial :direction :output :if-exists :supersede
                                 :external-format :utf-8)
      (with-standard-io-syntax
        ;; Plain strings, so that nothing needs a # to be read again.
        (let ((*print-readably* nil))
          (format out "(:CLOUD-VIEW-BOOKMARKS 1 :BOOKMARKS~% (")
          (dolist (bookmark bookmarks)
            (prin1 (bookmark-list bookmark) out)
            (format out "~%  "))
          (format out "))~%"))))
    (uiop:rename-file-overwriting-target partial file)))

(defun change-bookmarks (app function)
  "Write what FUNCTION makes of the bookmarks. They are read again before, because
another viewer may have changed them."
  (let ((bookmarks (funcall function (read-bookmarks))))
    (write-bookmarks bookmarks)
    (setf (app-bookmarks app) bookmarks)))

(defun known-bookmarks (app)
  (when (eq :unknown (app-bookmarks app))
    (setf (app-bookmarks app)
          (handler-case (read-bookmarks)
            (error (condition) (say app "~A" condition) '()))))
  (app-bookmarks app))

;;; Between bookmarks and nodes

(defun find-bookmarked (graph bookmark)
  "The node in GRAPH that BOOKMARK is on, or NIL if it is gone. The line only decides
between definitions that are named alike."
  (let ((nodes (remove-if-not
                (lambda (node)
                  (and (node-definition node) (null (node-owner node))
                       (eq (bookmark-kind bookmark) (node-kind node))
                       (string= (bookmark-label bookmark) (node-label node))
                       (string= (bookmark-package bookmark)
                                (definition-package (node-definition node)))))
                (graph-nodes graph))))
    (flet ((distance (node)
             (+ (abs (- (node-line node) (bookmark-line bookmark)))
                (if (string= (bookmark-file bookmark)
                             (uiop:native-namestring (node-file node)))
                    0 1000000))))
      (and (plusp (length nodes))
           (reduce (lambda (a b) (if (< (distance b) (distance a)) b a)) nodes)))))

(defun bookmarked-nodes (app visit)
  "A table from each node of VISIT with a bookmark to that bookmark."
  (let ((bookmarks (known-bookmarks app)) (graph (visit-graph visit))
        (cache (visit-bookmarks visit)))
    (unless (and cache (eq graph (first cache)) (eq bookmarks (second cache)))
      (let ((table (make-hash-table :test 'eq))
            (designator (project-designator (visit-project visit))))
        (dolist (bookmark (reverse bookmarks))
          (when (string= designator (bookmark-designator bookmark))
            (let ((node (find-bookmarked graph bookmark)))
              (when node (setf (gethash node table) bookmark)))))
        (setf cache (list graph bookmarks table)
              (visit-bookmarks visit) cache)))
    (third cache)))

(defun bookmark-of (app node)
  "The BOOKMARK on NODE of the current project, or NIL."
  (and node (gethash (definition-of node) (bookmarked-nodes app (current-visit app)))))

(defun go-to-node (app visit node)
  "Select NODE of VISIT, which is on screen, and move there."
  (let ((circle (visit-circle visit)))
    (when (and circle (not (gethash node (circle-places circle))))
      (leave-circle visit)
      (reset-camera app)))
  (select app node :focus t))

;;; Commands

(defun note-text (bookmark)
  (if (string= "" (bookmark-note bookmark)) nil (bookmark-note bookmark)))

(defun remove-bookmark (app bookmark)
  (change-bookmarks app (lambda (bookmarks)
                          (remove (bookmark-list bookmark) bookmarks
                                  :key #'bookmark-list :test #'equal))))

(defun set-bookmark (app visit node note)
  (let* ((old (gethash node (bookmarked-nodes app visit)))
         (definition (node-definition node)) (project (visit-project visit))
         (new (make-bookmark :designator (project-designator project)
                             :project (project-name project)
                             :kind (node-kind node) :label (node-label node)
                             :package (definition-package definition)
                             :file (uiop:native-namestring (node-file node))
                             :line (node-line node) :note note :date (date-text))))
    (change-bookmarks app (lambda (bookmarks)
                            (cons new (if old
                                          (remove (bookmark-list old) bookmarks
                                                  :key #'bookmark-list :test #'equal)
                                          bookmarks))))
    (say app "Bookmarked ~A. j goes to it from anywhere, and x removes it" (node-label node))))

(defun jump-to-bookmark (app bookmark)
  (visit-designator
   app (bookmark-designator bookmark)
   :then (lambda (visit)
           (let ((node (find-bookmarked (visit-graph visit) bookmark)))
             (cond (node
                    (go-to-node app visit node)
                    (say app "~A  ~A~@[  ~A~]" (node-label node) (node-place node)
                         (note-text bookmark)))
                   (t (read-from-minibuffer
                       app (format nil "~A is not there any more. Remove its bookmark? (yes or no) "
                                   (bookmark-label bookmark))
                       (lambda (answer)
                         (cond ((string-equal answer "yes")
                                (remove-bookmark app bookmark)
                                (say app "Removed the bookmark"))
                               (t (say app "Kept the bookmark")))))))))))

(defun selected-definition (app)
  (let ((node (and (selected app) (definition-of (selected app)))))
    (unless (and node (node-definition node))
      (error "Select a definition first, for example with a right click"))
    node))

(setf *command-group* "Bookmarks")

(defcommand bookmark-definition ("b") (app)
  "Bookmark the selection with a note, or change its note"
  (let* ((node (selected-definition app)) (visit (current-visit app))
         (old (bookmark-of app node)) (note (if old (bookmark-note old) "")))
    (read-from-minibuffer app (format nil "Note on ~A (may be empty): " (clip (node-label node) 40))
                          (lambda (text) (set-bookmark app visit node text))
                          :text note :point (length note))))

(defcommand delete-bookmark ("x") (app)
  "Remove the bookmark on the selection"
  (let* ((node (selected-definition app))
         (bookmark (or (bookmark-of app node)
                       (error "There is no bookmark on ~A" (node-label node)))))
    (remove-bookmark app bookmark)
    (say app "Removed the bookmark on ~A" (node-label node))))

(defcommand jump-to-definition ("j") (app)
  "Go to a bookmark, in any project"
  (let* ((bookmarks (or (setf (app-bookmarks app) (read-bookmarks))
                        (error "There are no bookmarks yet. b makes one on the selection")))
         (here (and (current-visit app)
                    (project-designator (visit-project (current-visit app)))))
         (names (loop for bookmark in (stable-sort
                                       (copy-list bookmarks)
                                       (lambda (a b) (and a (not b)))
                                       :key (lambda (bookmark)
                                              (equal here (bookmark-designator bookmark))))
                      for number from 1
                      collect (cons (format nil "~D. ~A  in ~A~@[  ~A~]" number
                                            (bookmark-label bookmark) (bookmark-project bookmark)
                                            (note-text bookmark))
                                    bookmark))))
    (read-from-minibuffer app "Go to the bookmark: "
                          (lambda (name)
                            (jump-to-bookmark app (or (cdr (assoc name names :test #'string=))
                                                      (error "There is no bookmark ~A" name))))
                          :candidates (matching-names (mapcar #'car names)))))
