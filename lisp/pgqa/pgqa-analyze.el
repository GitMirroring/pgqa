;; Copyright (C) 2016N Antonin Houska
;;
;; This file is part of PGQA.
;;
;; PGQA is free software: you can redistribute it and/or modify it under the
;; terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version.

;; PGQA is distributed in the hope that it will be useful, but WITHOUT ANY
;; WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
;; FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
;; details.

;; You should have received a copy of the GNU General Public License qalong
;; with PGQA. If not, see <http://www.gnu.org/licenses/>.

(defvar pgqa-analyze-buffer "*pgqa-analyze-log*"
  "Name of buffer to which `pgqa-analyze-query' function writes textual form
of the query tree.")

(defclass pgqa-problem ()
  (
   (message
    :initarg :message
    "Message that user should see")

   (node
    :initarg :node
    "Node the problem was found in")
   )

  "A problem identified during query analysis."
  )

(defclass pgqa-analyze-context ()
  (
   (problems
    :initarg :problems
    :initform nil
    :documentation "List of errors / warnings encountered during analysis."
    )
   )

  "Information passed across query tree nodes during analysis."
  )

(defmethod pgqa-analyze-node ((node pgqa-node) context)
  "Analyze query tree node and add error message / warning to the output list.

Note that new errors are added to the beginning of the list as it seems to be
cheaper. If the order matters, caller can simply call `reverse' on the result."

  ;; If particular node subclass does not have this method defined, no
  ;; analysis will take place.
  )

(defmethod pgqa-analyze-node ((node pgqa-from-list-entry) context)
  (let ((out-list (oref context problems)))
    ;; Parser should currently enforce the alias, but the error message is not
    ;; too user friendly. So we might allow absence of the alias in the
    ;; grammar someday and the analyzer complain here.
    (when (string= (oref node kind) "query")
      (if (null (slot-boundp node 'alias))
	  (push
	   (make-instance 'pgqa-problem
			  :message "Subquery must have an alizs"
			  :node node)
	   out-list))
      (let ((alias (oref node alias)))
	(when (slot-boundp alias 'cols)
	  (let* (
		 ;; The actual query is the first arg of the FROM list entry
		 ;; node.
		 (query (car (oref node args)))
		 (query-tlist (oref query target-expr))
		 (query-cols (oref query-tlist args))
		 (cols-tmp query-cols)
		 (has-asterisk))
	    ;; If the targetlist contanis an asterisk, we don't know how many
	    ;; output columns the query actually has.
	    (while (and (null has-asterisk) cols-tmp)
	      (let ((expr (oref (car cols-tmp) expr)))
		(cl-assert (eq (eieio-object-class expr) 'pgqa-obj)
			   "Target list entry has wrong data type.")
		(dolist (e (oref expr args))
		  (if (string= e "*")
		      (setq has-asterisk t))
		  )
		)
	      (setq cols-tmp (cdr cols-tmp)))

	    (unless has-asterisk
	      (let* ((ncols-query (length query-cols))
		     (arg-list (oref alias cols))
                     (ncols-alias (length (oref arg-list args))))
		(if (>
		     ncols-alias
		     ncols-query)
		    (push
		     (make-instance
		      'pgqa-problem
		      :message
		      (format
		       "Subquery has %d columns available but %d columns specified in the alias"
		       ncols-query ncols-alias)
		      :node alias)
		     out-list))
		)
	      )
	    )
	  )
	)
      (oset context problems out-list))
    )
  )

(provide 'pgqa-analyze)
