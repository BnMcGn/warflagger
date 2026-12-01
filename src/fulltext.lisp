(in-package :warflagger)


(defparameter *fulltext* (make-instance 'montezuma:index
                                    :path wf/local-settings:*fulltext-cache-path*
                                    :default-search-field "*"))


;;What do we index per item?
;;Text, obviously.
;;But also, hashtags. Do we have that yet? Want ranking of hashtags.
;;Also, public ids. Separate search!

(defun make-opinion-index-item (iid)
  (restart-case
      (let* ((doc (make-instance 'montezuma:document))
             (opinion (wf/ipfs:ipfs-opinion iid))
             (warstats (wf/ipfs:ipfs-warstats iid))
             (fields
               (list
                (montezuma:make-field "id" iid)
                (montezuma:make-field "comment" (gadgets:assoc-cdr :clean-comment opinion))
                (montezuma:make-field "hashtags"
                                      (string-join #\Space (gethash :hashtags warstats)))
                ;; Maybe later...
                ;(montezuma:make-field "tt-thread" (gethash :tt-thread warstats) :index nil)
                )))
        ;;FIXME: For now we just don't index tt-thread items.
        ;; Some day will want them for advanced user searches.
        (unless (gethash :tt-thread warstats)
          (dolist (f fields)
            (montezuma:add-field doc f))
          doc))
    (skip-opinion () nil)))

(defun make-rooturl-index-item (rooturl)
  (restart-case
      (let* ((doc (make-instance 'montezuma:document))
             (warstats (wf/ipfs:ipfs-warstats rooturl))
             (text (gethash :text (wf/ipfs:ipfs-text-info-for-rooturl rooturl)))
             (title (gethash :title (wf/ipfs:ipfs-title-info-for-rooturl rooturl)))
             (fields
               (list
                (montezuma:make-field "id" rooturl)
                (montezuma:make-field "title" title)
                (montezuma:make-field "text" text)
                (montezuma:make-field "hashtags"
                                      (string-join #\Space (gethash :hashtags warstats))))))
        (dolist (f fields)
          (montezuma:add-field doc f))
        doc)
    (skip-rooturl () nil)))

(defun list-of-candidates ()
  (cl-utilities:collecting
    (dolist (rurl (all-rooturls))
      (when rurl
        (cl-utilities:collect (make-rooturl-index-item rurl)))
      (dolist (iid (let ((warflagger:*id-return-type* :iid))
                     (opinion-ids-for-rooturl rurl)))
        (when-let ((iitem (make-opinion-index-item iid)))
          (cl-utilities:collect iitem))))))

(defun add-all-simple ()
  (dolist (doc (list-of-candidates))
    (montezuma:add-document-to-index *fulltext* doc)))

;;TODO:
; - figure out how to update single items in index.

;;FUTURE:
; - search by author, perhaps including refs made by author.

;;THings to add:
; already indexed: how to detect?
; optional tt-thread searches
; special id search
; search by author


(defun simple-search (query &key (offset 0) (limit 10))
  (let ((query (substitute #\Space #\Colon query)))
    (montezuma:search
     *fulltext*
     (format nil "title:~a OR text:~a OR comment:~a" query query query)
     :num-docs limit
     :first-doc offset)))

(defun doc->thing (item)
  ;;Do we need :key in the thing?
  (let* ((docid (montezuma:doc item))
         (doc (montezuma:get-document *fulltext* docid))
         (id (montezuma:field-data (montezuma:document-field doc "id"))))
    (hu:hash
     (:id id)
     (:key (if (iid-p id)
               (take-one (get-col-by-col (colm 'id) (colm 'opinion 'iid) id))
               (get-rooturl-id id)))
     (:type (if (iid-p id) :opinion :rooturl)))))

