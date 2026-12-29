(require 'org)
(require 'org-element)
(require 'json)
(unless (equal (org-version) "9.8.7") (error "Need Org 9.8.7, got %s" (org-version)))
(setq org-element-use-cache nil)
;; An input may refer to a setup file on disk or on another machine.
(advice-add 'org-file-contents :override (lambda (&rest _) nil))

(defun reference-end (kind start end post)
  (cond
   ((memq kind '(org-data headline section)) end)
   ((eq kind 'table-cell) (if (eq (char-before end) ?|) (1- end) end))
   ((eq kind 'line-break) (+ start 2))
   ((memq kind org-element-all-objects) (- end post))
   (t (save-excursion
        (goto-char end)
        ;; Org counts an unfinished blank line at EOF in :post-blank too.
        (when (and (> post 0) (not (bolp))
                   (save-excursion (skip-chars-backward " \t" start) (bolp)))
          (beginning-of-line))
        (while (and (> (point) start) (bolp)
                    (save-excursion (forward-line -1) (looking-at "[ \t]*$")))
          (forward-line -1))
        (point)))))

(defun reference-id (node)
  (let* ((kind (org-element-type node))
         (a (org-element-property :begin node))
         (b (org-element-property :end node)))
    (when (and a b)
      (list kind (1- a) (1- (reference-end kind a b (or (org-element-property :post-blank node) 0)))))))

(defun reference-tag (tag)
  ;; Printing a secondary string expands link abbreviations and inserts weekdays.
  (and tag (mapconcat (lambda (piece)
                        (if (stringp piece) (substring-no-properties piece)
                          (buffer-substring-no-properties (org-element-property :begin piece)
                                                          (org-element-property :end piece)))) tag "")))

(defun reference-fields (node keys)
  (mapcar (lambda (key)
            (let ((x (org-element-property key node)))
              (cond ((eq key :tag) (reference-tag x))
                    ((stringp x) (substring-no-properties (if (eq key :bullet) (string-trim x) x)))
                    ((and x (symbolp x)) (symbol-name x))
                    (t x)))) keys))

(defun reference-date (node)
  (when node
    (append (reference-id node)
            (reference-fields node '(:type :year-start :month-start :day-start :hour-start :minute-start
                                     :year-end :month-end :day-end :hour-end :minute-end
                                     :repeater-type :repeater-value :repeater-unit
                                     :warning-type :warning-value :warning-unit)))))

(defun reference-parts (node kind)
  (pcase kind
    ('timestamp (nthcdr 3 (reference-date node)))
    ('clock (list (org-element-property :duration node) (reference-date (org-element-property :value node))))
    ('planning (mapcar (lambda (key) (reference-date (org-element-property key node)))
                       '(:scheduled :deadline :closed)))
    (_ (reference-fields node
         (pcase kind
           ('headline '(:level :todo-keyword :todo-type :priority :raw-value :tags))
           ('item '(:bullet :checkbox :counter :tag))
           ('link '(:format :type :path :search-option))
           ('src-block '(:language :switches :parameters))
           ('example-block '(:switches))
           ('inline-src-block '(:language :parameters :value))
           ((or 'babel-call 'inline-babel-call) '(:call :inside-header :arguments :end-header))
           ((or 'table 'table-row 'plain-list 'export-block) '(:type))
           ((or 'footnote-definition 'footnote-reference) '(:label))
           ('node-property '(:key :value))
           ('citation-reference '(:key))
           ((or 'target 'radio-target 'code 'verbatim 'statistics-cookie 'latex-fragment) '(:value))
           ('entity '(:name))
           ('export-snippet '(:back-end :value)))))))

(defun reference-rows (text)
  (with-temp-buffer
    (insert (replace-regexp-in-string "\r\n" "\n" text))
    (let ((org-mode-hook nil) (text-mode-hook nil)) (org-mode))
    (org-element-update-syntax)
    (let ((keywords (make-hash-table :test 'eql)) rows)
      (org-element-map (org-element-parse-buffer)
          (append org-element-all-elements org-element-all-objects)
        (lambda (node)
          (let* ((id (reference-id node)) (kind (car id))
                 (beg (org-element-property :begin node))
                 (post (org-element-property :post-affiliated node))
                 (parent (org-element-property :parent node)))
            (when id
              (when (and post (< beg post))
                (save-excursion
                  (goto-char beg)
                  (while (< (point) post)
                    (let ((start (point)))
                      (forward-line)
                      (let ((keyword (list 'keyword (1- start) (1- (point)))))
                        (puthash start keyword keywords)
                        (push (append keyword (list id)) rows))))))
              ;; Objects in an affiliated keyword have no :parent in Org.
              (let ((owner (or (and parent (reference-id parent))
                               (save-excursion (goto-char beg) (gethash (line-beginning-position) keywords)))))
                (unless owner (error "Missing parent for %S" id))
                (push (append id (list owner) (reference-parts node kind)) rows)))))
        nil nil nil t)
      (vconcat rows))))

(let ((input (pop command-line-args-left)) (output (pop command-line-args-left))
      (coding-system-for-write 'utf-8-unix) (coding-system-for-read 'utf-8-unix))
  (dolist (type command-line-args-left) (org-link-set-parameters type :follow #'ignore))
  (setq command-line-args-left nil)
  (dolist (file (directory-files input t "\\.org\\'"))
    (let ((rows (reference-rows (with-temp-buffer (insert-file-contents file) (buffer-string)))))
      (with-temp-file (expand-file-name (file-name-base file) output)
        (insert (json-encode rows))))))
