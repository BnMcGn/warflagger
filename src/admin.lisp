(in-package #:cl-user)

(defpackage #:wf/admin
  (:use #:cl #:gadgets #:alexandria #:access #:sql-stuff #:clsql))

(in-package #:wf/admin)



;;Thread tool

(defun all-worker-threads ()
  (remove-if-not
   (lambda (x)
     (search "hunchentoot-worker-" (bt:thread-name x)))
   (bt:all-threads)))

(defun all-ipns-threads ()
  (remove-if-not
   (lambda (x)
     (search "update ipns" (bt:thread-name x)))
   (bt:all-threads)))

(defun clear-worker-threads ()
  (mapcar #'bordeaux-threads:destroy-thread (all-worker-threads)))

(defun clear-ipns-threads ()
  (mapcar #'bordeaux-threads:destroy-thread (all-ipns-threads)))

;;Posting tools


(defparameter *user* nil)
(defparameter *target* nil)
(defparameter *posting-method* nil)
(defparameter *posting-directory* nil)
(defparameter *opinion-queue* nil)
(defparameter *alternate-base-url* nil)

(defun save-to-opinion-store (key opinion)
  (unless warflagger:*opinion-store*
    (setf warflagger:*opinion-store* (make-hash-table :test #'equal)))
  (setf (gethash key warflagger:*opinion-store*)
        ;;FIXME: extend opinion?
        opinion))

(defun post (opinion) (%post opinion *posting-method*))
(defgeneric %post (opinion posting-method))
(defmethod %post (opinion (posting-method (eql :directory)))
  (if *posting-directory*
      (save-to-opinion-store
       (warflagger::save-opinion-to-folder opinion *posting-directory*)
       opinion)
      (error "Can't post to directory with *posting-directory* unset")))
;;FIXME:: add a non-post, save in memory

;;Opinion makers

(defun prep-opinion (&key comment excerpt excerpt-offset flag reference
                          (target *target*) (author *user*))
  (prep-opinion-alist
   (list*
    (when comment (cons :comment comment))
    (when excerpt (cons :excerpt excerpt))
    (when excerpt-offset (cons :excerpt-offset excerpt-offset))
    (when flag (cons :flag flag))
    (when reference (cons :reference reference)))
   :target target :author author))

(defun prep-opinion-alist (opinion &key (target *target*) (author *user*))
  (let ((have-author (assoc :author opinion))
        (have-target (assoc :target opinion)))
    (list*
     (unless have-target
       (if target (cons :target target) (error "No target available")))
     (unless have-author
       (if author (cons :author author) (error "No author available")))
     (cons :url
           (let ((wf/local-settings:*base-url* (or *alternate-base-url* wf/local-settings:*base-url*)))
             (warflagger:make-opinion-url opinion)))
     (cons :rooturl
           (warflagger:get-rooturl-by-id (warflagger:find/store-root-url target)))
     opinion)))

(defun comment (comment)
  (post (prep-opinion :flag (list :custodial :blank) :comment comment)))

(defun suggest-text (text)
  (comment (format nil "#(suggest-target-text)~%~a" text)))

(defun suggest-title (text)
  (comment (format nil "#(suggest-target-title)~%~a" text)))

;;FIXME: always fetches original text, not updates. Also, should we do :clean-comment?
(defun target-text (&optional (target *target*))
  "Target is specified by url or iid, generally in the *target* var."
  (if (warflagger:iid-p target)
      (or (and *local-opinion-store*
               (assoc-cdr :comment (gethash target *local-opinion-store*)))
          (error "IID target not found"))
      (gethash :text (warflagger:text-server-dispatcher target))))


;;CSV input format:
;; - first row is header
;; Fields: flag, optional: comment, reference

(defun %parse-csv-row (row)
  (list
   :flag
   (let ((flag (warflagger::flag-to-lisp (car row))))
     (if (warflagger:recognized-flag-p flag)
         flag
         (error "Bad Flag")))
   :comment
   (when (second row)
     (unless (stringp (second row))
       (error "Comment should be string or nil"))
     (if (< 5000 (length (second row)))
         (error "Comment too long")
         (second row)))
   :reference
   (when (third row)
     (if (warflagger:url-p (third row))
         (third row)
         (error "Reference is not an URL")))))

(defun %parse-csv-opinion-input (source)
  (mapcar #'%parse-csv-row (cdr (cl-csv:read-csv source))))

;;Assumes a db backend
(def-query iid-search (search)
  (mapcar
   #'car
   (query-marker
    (select (colm 'opinion 'iid)
      :from (tabl 'opinion)
      :where (sql-like (colm 'opinion 'iid) (strcat "%" search "%"))))))

(def-query rooturl-search (search)
  (mapcar
   #'car
   (query-marker
    (select (colm 'rooturl 'rooturl)
      :from (tabl 'rooturl)
      :where (sql-like (colm 'rooturl 'rooturl) (strcat "%" search "%"))))))

(def-query reference-search (search)
  (mapcar
   #'car
   (query-marker
    (select (colm 'reference 'reference)
      :from (tabl 'reference)
      :where (sql-like (colm 'reference 'reference) (strcat "%" search "%"))))))

(def-query comment-search (search)
  (mapcar
   #'car
   (query-marker
    (select (colm 'comment 'id)
      :from (tabl 'comment)
      :where (sql-like (colm 'comment 'comment) (strcat "%" search "%"))))))


(defun server-tmp-path (appendage)
  (concatenate 'string "/home/cluestick/tmp/" appendage))

(defun write-hiccup (iid fname &key fullname)
  (with-open-file (s (if fullname fname (server-tmp-path fname)))
    (ipfs:with-files-write
        (sout (wf/ipfs:ipfs-opinion-path iid "hiccup.edn") :create t :truncate t)
      (uiop:copy-stream-to-stream s sout))
    (wf/ipfs:update-ipns)))

;;(with-open-file (s #p"~/tmp/file.edn")
;;  (ipfs:with-files-write
;;      (sout (wf/ipfs:ipfs-opinion-path tiid "hiccup.edn") :create t :truncate t)
;;    (uiop:copy-stream-to-stream s sout)))


(defun ipfs-host-id ()
  (cdr (assoc "ID" (ipfs:id) :test #'string-equal)))

;; Dump tool

(defun display-opinion (iid stream)
  (gadgets:with-alist-keys ((:flag :authorname :comment :reference) (warflagger::add-extras-to-opinion (warflagger:opinion-by-id iid) ""))
    (princ iid stream)
    (terpri stream)
    (format stream "~a ~a" flag authorname)
    ;;FIXME: use :clean-comment?
    (when comment
      (print comment stream))
    (when reference
      (format stream "~&Reference: ~a" reference))))

(defun display-rooturl (rooturl stream)
  (format stream "Article: ~a" rooturl)
  (let ((tinfo (handler-case
                   (wf/ipfs:ipfs-title-info-for-rooturl rooturl)
                 (t (e)
                   (declare (ignore e))
                   (hu:hash (:title "NO TITLE FOUND"))))))
    (alexandria:when-let ((title (gethash :title tinfo)))
      (princ title stream))))

(defun rooturl-discussion-summary (rooturl &optional (stream *standard-output*))
  (display-rooturl rooturl stream)
  (dolist (iid (let ((warflagger:*id-return-type* :iid))
                 (warflagger:opinion-ids-for-rooturl rooturl)))
    (terpri stream)
    (terpri stream)
    (display-opinion iid stream)))

(defun discussion-summary (rooturl &optional (stream *standard-output*))
  (let* ((discroot (warflagger:discussion-root-of rooturl))
         (disctree (nth-value 1 (warflagger:discussion-tree-for-root discroot nil)))
         (disclist (gadgets:flatten-when #'identity disctree)))
    (rooturl-discussion-summary (warflagger:get-rooturl-by-id (car disclist)) stream)
    (dolist (rootid (cdr disclist))
      (terpri stream)
      (terpri stream)
      (terpri stream)
      (rooturl-discussion-summary (warflagger:get-rooturl-by-id rootid) stream))))

(defun text-summary (rooturl)
  (let* ((tinfo (wf/ipfs::ipfs-text-info-for-rooturl rooturl))
         (tsource (gethash :text-source tinfo)))
    (format t "~&Found ~a Initial ~a Unicode ~a~&"
            (if (gethash :text tinfo) "Y" "N")
            (if (eq :initial tsource) "Y" "N")
            (if (may-have-bad-uc (gethash :text tinfo)) "Y" "N"))))

(defun all-external-urls ()
  (let* ((urlist (concatenate 'list (warflagger:all-rooturls)
                              (warflagger:all-proper-references)))
         (urlist (remove-if #'warflagger:iid-p urlist))
         (urlist (remove-if
                  (alexandria:rcurry
                   #'gadgets:sequence-starts-with "http://warflagger.net/")
                  urlist))
         (urlist (remove-if
                  (alexandria:rcurry
                   #'gadgets:sequence-starts-with "https://warflagger.net/")
                  urlist)))
    urlist
    (remove-duplicates urlist :test #'equal)))

(defun text-report ()
  (dolist (url (all-external-urls))
    (let* ((tinfo (wf/ipfs::ipfs-text-info-for-rooturl url))
           (tsource (gethash :text-source tinfo))
           (text (gethash :text tinfo))
           (initial (eq :initial tsource))
           (baduc (may-have-bad-uc text)))
      (when (or (not text)
                (and initial baduc))
        (print url)
        (print (get-extracted-text-cid url))
        (text-summary url)))))

(defun may-have-bad-uc (seq)
  (find #\latin_capital_letter_a_with_tilde seq))

(defun may-also-have-bad-uc (seq)
  (find #\latin_small_letter_a_with_acute seq))

(defun get-extracted-text-cid (rooturl)
  (assoc-cdr "Hash"
             (ipfs:files-stat (wf/ipfs:ipfs-rooturl-path rooturl "extracted-text.txt"))
             :test #'equal))

(defun rooturls-by-recentness ()
  (sort (all-external-urls)
        #'string>
        :key (lambda (x)
               (let ((ts (nth-value 1 (warflagger:latest-mention x))))
                 (print (and ts (clsql-helper:print-timestamp ts)))))))

;;; (mapcar #'display-rooturl-summary rooturls)

;;quick search and save
;;FIXME: refactor the defparameters
(defun sid (frag)
  (let ((iids (iid-search frag)))
    (if (length1 iids)
        (progn (defparameter iid (car iids))
               (defparameter id (gadgets:assoc-cdr :id (warflagger:opinion-by-id iid))))
        iids)))

(defun iid-storage-check (iid)
  (let* ((opinion (warflagger:opinion-by-id iid))
         (treefile (wf/ipfs:ipfs-rooturl-path
                   (gadgets:assoc-cdr :rooturl opinion)
                   "opinion-tree.data"))
         (treelink (strcat wf/local-settings:*base-url*
                           "ipns/"
                           wf/local-settings:*ipns-host*
                           treefile))
         (localink (strcat "http://127.0.0.1:8080/" "ipns/"
                           wf/local-settings:*ipns-host*
                           treefile)))
    (values (and opinion t)
            (and (wf/ipfs::ipfs-opinion-exists-p iid) t)
            (and (wf/ipfs::ipfs-warstats-for-opinion iid) t)
            (and (search iid (ipfs:files-read treefile)) t)
            (and (search iid (tryit (dexador:get treelink :insecure t))) t)
            (and (search iid (tryit (dexador:get localink :insecure t))) t))))

(defun %eligible-comment (opid)
  (let ((comment (gadgets:assoc-cdr :comment (warflagger:opinion-by-id opid))))
    (when comment
      (unless (gadgets:sequence-starts-with comment "#(suggest-target-")
        comment))))

(defun author-comments (identity)
  (let* ((author (if (integerp identity) identity (warflagger:find-author-id identity)))
         (opids (sort (warflagger:author-opinions author) #'<)))
    (remove nil (mapcar #'%eligible-comment opids))))

(defun emit-comments (comments)
  (with-open-file (s *shove* :direction :output :if-exists :supersede
                     :if-does-not-exist :create)
    (dolist (c comments)
      (princ c s)
      (terpri s) (terpri s) (terpri s))))

(defparameter *shove* (gadgets:homedir-relative-pathname "tmp/shovd"))

(defun shove> (itm)
  (with-open-file (s *shove* :direction :output :if-exists :supersede
                             :if-does-not-exist :create)
    (princ itm s)))

(defun shove>> (itm)
  (with-open-file (s *shove* :direction :output :if-exists :append
                     :if-does-not-exist :create)
    (princ itm s)))
