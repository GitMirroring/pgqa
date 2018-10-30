;; Copyright (C) 2016 Antonin Houska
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

(require 'semantic)
(require 'semantic/lex)
(require 'semantic/wisent/comp)
(require 'pgqa-dump)
;; pgqa-dump-raw contains macros.
(eval-when-compile
  (require 'pgqa-dump-raw))

(setq wisent-parse-verbose-flag t)

;; TODO Try defvar at top level instead of doing the setup each time.
(define-lex-regex-analyzer semantic-lex-error
  "Detect any unrecognized character. Must be the last analyzer tried."
  "."
  ;; TODO Get both character and line number from the parser state.
  (error "Unrecognized character"))

;; SQL string must accept double apostrophe as well as double quotation mark.
(define-lex-simple-regex-analyzer semantic-lex-string-sql
  "Recognize SQL string."
  "\\('\\([^']\\|\\(''\\)\\)*'\\)\\|\\(\"\\([^\"]\\|\\(\"\"\\)\\)*\"\\)"
  'string)

;; Instead of semantic-lex-punctuation analyzer we use
;; semantic-lex-punctuation-multi, to cover multi-character operators.
(define-lex-regex-analyzer semantic-lex-punctuation-multi
  "Detect and create punctuation token, which possibly consists of multiple
characters."
  "\\(\\s.\\|\\s$\\|\\s'\\)" 'punctuation
  (let ((beginning (match-beginning 0))
	(end (match-end 0))
	(is-dot)
	(width-max 0))

    (save-excursion
      (goto-char beginning)
      (setq is-dot (looking-at "\\.")))

    ;; Find the end of the (supposed) operator, but do not consider a dot to
    ;; be part of any operator.
    (when (null is-dot)
      (setq end (re-search-forward "\\(\\s.\\|*\\)*"
				   (+ (point) pgqa-max-operator-length)))

      ;; Treat the special case of a colon or a comma following an asterisk in
      ;; the role of a column wildcard.
      (save-excursion
	(goto-char (1- end))
	(if (and (looking-at "\\(;\\|,\\)") (> (- end beginning) 1))
	  (setq end (1- end)))))

    (semantic-lex-push-token
     (semantic-lex-token
      'punctuation beginning end))))

;; TODO Add a function to kill "orphan query buffers". User can create them by
;; killing the root buffer, after having removed all query buffer links from
;; it.

(defvar pgqa-automaton nil)

;; If non-nil, pgqa-parse always calls pgqa-init-parser. This is useful during
;; development, when the grammar is changed rather often. nil implies that the
;; parser is only initialized only.
(defvar pgqa-parser-always-init nil)

;; Keywords are stored in a hash table, so that it's easy for the parser to
;; check whether a token is a keyword.
(defvar pgqa-keyword-hash nil)

;; Likewise, store other terminal strings in a hash, to decide quickly if
;; token should be considered a terminal.
;;
;; TODO Consider using a single hash for all terminals.
;;
;; TODO A function that performs all the operator-related initializations, so
;; that it's easy to reload custom operators from PG.
(defvar pgqa-terminal-hash nil)

;; Precedence constants. Do not use the numbers directly.
;;
;; Note that these constants only find their way to the `pgqa-operator' class
;; (for the sake of dump), not to parser.
(defconst pgqa-precedence-cast		10)
(defconst pgqa-precedence-uminus        9)
(defconst pgqa-precedence-times         8)
(defconst pgqa-precedence-add           7)
(defconst pgqa-precedence-other         6)
(defconst pgqa-precedence-like          5)
(defconst pgqa-precedence-cmp           4)
(defconst pgqa-precedence-test          3)
(defconst pgqa-precedence-not           2)
(defconst pgqa-precedence-and           1)
(defconst pgqa-precedence-or            0)
(defconst pgqa-precedence-comma         -1)

;; As the grammar definition does not accept terminals in the form of string,
;; a symbol must exist to represent each terminal. We can't use hard-wired
;; symbols in general because PostgreSQL allows user to define custom
;; operators. Therefore we generate symbols for operators by adding numeric
;; prefix to per-group symbol.
;;
;; Each operator group is specific by the "base" symbol, precedence and the
;; actual list of operators. If associativity differs while precedence is
;; equal, use separate groups too.
;;
;; Note that pgqa-precedence-uminus is not used by any group.
(defvar pgqa-operator-group-cast
  '(OPGROUP-CAST pgqa-precedence-cast "::"))

(defvar pgqa-operator-group-times
  ;; ?* isn't there on purpose. It has to be treated separate because of its
  ;; use as a wildcard. See all references to this group.
  '(OPGROUP-TIMES pgqa-precedence-times "/"))

;; Operators defined in the pg_operator catalog are treated equally when
;; terminal symbols are concerned (they have the same precedence), so they all
;; have the same OPGROUP-CAT symbol prefix. However we need them separate when
;; creating grammar rules.
;;
;; First, the binary operators. Use this query to retrieve the list.
;;
;; SELECT  string_agg(DISTINCT '"' || oprname || '"', ' ')
;; FROM    pg_operator
;; WHERE   oprleft > 0 AND oprright > 0 AND oid < 16384
;; 	AND oprname NOT IN ('>', '<', '=', '<=', '>=', '<>', '/', '*',
;; 	'+', '-');
;;
(defvar pgqa-operator-group-cat-bin
  '(OPGROUP-CAT
    pgqa-precedence-other
    "^" "~~" "~~*" "~<~" "~<=~" "~=" "~>~" "~>=~" "~" "~*" "<^" "<<=" "<<|"
    "<<" "<->" "<?>" "<@" "<#>" ">^" ">>=" ">>" "|>>" "||" "|" "|&>" "->>"
    "->" "-|-" "!~~" "!~~*" "!~" "!~*" "?||" "?|" "?-|" "?-" "?" "?&" "?#"
    "@>" "@" "@@" "@@@" "*<=" "*<>" "*<" "*=" "*>=" "*>" "&<|" "&<" "&>" "&"
    "&&" "#<=" "#<>" "#<" "#=" "#>=" "#>>" "#>" "#-" "#" "##" "%"
))

;; pg_operator - unary prefix.
;;
;; SELECT  string_agg(DISTINCT '"' || oprname || '"', ' ')
;; FROM    pg_operator
;; WHERE   oprleft = 0 AND oprright > 0 AND oid < 16384
;; 	AND oprname NOT IN ('>', '<', '=', '<=', '>=', '<>', '/', '*',
;; 	'+', '-');
(defvar pgqa-operator-group-cat-prefix
  '(OPGROUP-CAT
    pgqa-precedence-other
    "~" "||/" "|/" "|" "!!" "?|" "?-" "@-@" "@" "@@" "#"))

;; pg_operator - unary postfix.
;;
;; SELECT  string_agg(DISTINCT '"' || oprname || '"', ' ')
;; FROM    pg_operator
;; WHERE   oprleft > 0 AND oprright = 0 AND oid < 16384
;; 	AND oprname NOT IN ('>', '<', '=', '<=', '>=', '<>', '/', '*',
;; 	'+', '-');
(defvar pgqa-operator-group-cat-postfix
  '(OPGROUP-CAT pgqa-precedence-other "!"))

;; Construct a special group for declaration of terminals contained in the
;; `orig' list but not contained in `excl'. This is to ensure that Wisent does
;; not complain about "redefining precedence" of a terminal.
;;
;; In effect, such "ambiguous" operators will be declared as left-associative,
;; as this is important to parse them in the "binary context". On the other
;; hand, associativity is not important for an unary operator, but it
;; shouldn't break things if remains left-associative due to the ambiguity.
;;
;; XXX Not all uses of the operator groups need the symbol, and it appears to
;; be redundant here. Is this worth restructuring the data?
(defun pgqa-operator-group-excl (orig excl)
  (let ((result)
	(orig-ops (cdr (cdr orig)))
	(excl-ops (cdr (cdr excl))))

    (dolist (i orig-ops)
      (if (null (member i excl-ops))
	  (push i result)))

    (append
     (list 'OPGROUP-CAT 'pgqa-precedence-other) result))
  )

;; Unique set of operators present in PG catalog (pg_operator) is useful
;; sometimes (although the duplicates probably wouldn't be fatal).
(defvar pgqa-operators-catalog
  (let ((ops-cat))
    (setq ops-cat (seq-concatenate 'list
				   (cdr (cdr pgqa-operator-group-cat-bin))
				   (cdr (cdr  pgqa-operator-group-cat-prefix))
				   (cdr (cdr pgqa-operator-group-cat-postfix))))
    (setq ops-cat (delete-dups ops-cat))
    (setq ops-cat (append '(OPGROUP-CAT pgqa-precedence-other) ops-cat))))

(defvar pgqa-operator-group-like
  '(OPGROUP-LIKE pgqa-precedence-like "LIKE"))

;; Put BETWEEN and IN into a separate group, for the sake of rule creation.
(defvar pgqa-operator-group-like-special
  '(OPGROUP-BETWEEN pgqa-precedence-like "BETWEEN" "IN"))

(defvar pgqa-operator-group-cmp
  '(OPGROUP-CMP pgqa-precedence-cmp ">" "<" "=" "<=" ">=" "<>"))

(defvar pgqa-operator-group-test
  '(OPGROUP-TEST pgqa-precedence-test "IS" "ISNULL" "NOTNULL"))

(defvar pgqa-operator-group-not
  '(OPGROUP-NOT pgqa-precedence-not "NOT"))

(defvar pgqa-operator-group-and
  '(OPGROUP-AND pgqa-precedence-and "AND"))

(defvar pgqa-operator-group-or
  '(OPGROUP-OR pgqa-precedence-or "OR"))

;; Sublinks are actually not operators, but should be treated alike in various
;; contexts.
(defvar pgqa-operator-group-sublink
  '(OPGROUP-SUBLINK nil "EXISTS" "ANY" "ALL"))

(defvar pgqa-operator-groups
  (list pgqa-operator-group-cast
	pgqa-operator-group-times pgqa-operators-catalog
	pgqa-operator-group-like pgqa-operator-group-like-special
	pgqa-operator-group-cmp
	pgqa-operator-group-test pgqa-operator-group-not
	pgqa-operator-group-and pgqa-operator-group-or
	pgqa-operator-group-sublink))

;; List of all operators (only strings, no metadata from the groups above).
(defvar pgqa-all-operators
  (let ((result))
    (dolist (g pgqa-operator-groups)
      (let ((ops (cdr (cdr g))))
	(dolist (op ops)
	  (push op result))
	)
      )
    result)
  )

;; Operators which are considered keywords.
;;
;; These are kept separate for the sake of highlighting: although
;; `pgqa-operator-face' will eventually be assigned to them, highlighting them
;; using `font-lock-keyword-face' until parsing has completed seems useful.
;;
(defvar pgqa-keyword-operators
  (let ((result))
    (dolist (op pgqa-all-operators)
      (if (string-match "[A-Z]+" op)
	  (push op result)))
    result)
  )

;; This is needed in semantic-lex-punctuation-multi analyzer.
(defvar pgqa-max-operator-length 0
  "Maximum length among non-keyword operators")

;; Terminals not contained explicitly in any group above. These can also be
;; used as a symbol in the grammar definition.
(defvar pgqa-terminals-non-grouped
  '(DOUBLE PRECISION))

;; Like above, but only containing a single char.
(defvar pgqa-char-terminals-non-grouped
  '(?\; ?. ?, ?* ?+ ?- ?\) ?\( ))

;; Create gramar rule for binary operator.
;;
;; Subclass of pgqa-operator can be passed in, otherwise it defaults to
;; pgqa-operator.
(defun pgqa-create-binop-expr-rule (op opsym prec expr-input
				       &optional prec-nonterm)
  (setq pattern
	(list expr-input opsym expr-input))
  (setq action
	(list 'make-instance
	      pgqa-operator
	      :op op :args '(list $1 $3)
	      :prec prec
	      :region '(pgqa-union-regions $region1 $1
					   $region3 $3)
	      :gui '(pgqa-gui-node
		     :region (car $region2)
		     :parent-kind 'operator)))
  (if prec-nonterm
      (list pattern prec-nonterm action)
    (list pattern action)))

;; Create gramar rule for unary prefix operator.
;;
;; `prec-nonterm' is precedence of the non-terminal (expression) for which
;; we're constructing the rule. In contrast, `prec' is precedence used merely
;; to print the query. This is only to handle the special case of unary plus
;; and minus operators. (Nothing like that is needed for postfix operators, as
;; these - being all the user operators - have precedence different from
;; possibly confilicting core operators.)
(defun pgqa-create-prefix-unop-expr-rule
    (op opsym prec expr-input &optional prec-nonterm)
  (setq pattern
	(list opsym expr-input))
  (setq action
	(list 'make-instance
	      pgqa-operator
	      :op op :args '(list $2)
	      :prec prec
	      :region '(pgqa-union-regions $region1 $1
					   $region2 $2)
	      :gui '(pgqa-gui-node :region (car $region1)
				   :parent-kind 'operator)))
  (if prec-nonterm
      (list pattern prec-nonterm action)
    (list pattern action)))

;; Likewise, create a rule for postfix operator.
(defun pgqa-create-postfix-unop-expr-rule
    (op opsym prec expr-input &optional prec-nonterm)
  (setq pattern
	(list expr-input opsym))
  (setq action
	(list 'make-instance
	      pgqa-operator
	      :op op :args '(list $1)
	      :prec prec
	      :postfix t
	      :region '(pgqa-union-regions $region1 $1
					   $region2 $2)
	      :gui '(pgqa-gui-node
		     :region (car $region2)
		     :parent-kind 'operator)))
  (if prec-nonterm
      (list pattern prec-nonterm action)
    (list pattern action))
  )

;; Some sublinks can have both query and (array) expression as an
;; argument. Pass arg_query as appropriate.
(defun pgqa-create-sublink-expr-rule (kind arg_query)
  (list
   ;; Pattern
   (list (gethash kind pgqa-terminal-hash)
	 ;; Use expr-restr non-terminal instead of expr because logical
	 ;; operators cannot produce arrays.
	 ?\( (if arg_query 'query 'expr-restr) ?\))

   ;; Action
   (list 'make-instance
	 pgqa-sublink
	 :op kind :args '(list $3)
	 :prec nil
	 :region '(pgqa-union-regions $region1 $1
				      $region4 $4)

	 :gui '(pgqa-gui-node :region (car $region1)
			      :parent-kind 'operator)
	 )
   )
  )

(defun pgqa-create-in-expr-rule (input)
  (list
   ;; Pattern
   (list 'expr-restr
	 (gethash "IN" pgqa-terminal-hash)
	 ?\( input ?\))

   ;; Action
   (list 'make-instance
	 pgqa-operator
	 :op "IN" :args '(list $1 $4)
	 :prec pgqa-precedence-like
	 :region '(pgqa-union-regions $region1 $1
				      $region5 $5)

	 :gui '(pgqa-gui-node :region (car $region2)
			      :parent-kind 'operator)
	 )
   )
  )

;; Create rules for given operator group and add them to the list which is
;; eventually used to generate the grammar.
(defun pgqa-create-operator-rules (group result op-hash create-func
					 expr-input &optional prec-nonterm)
  (let* ((gsym (car group))
	 (rest (cdr group))
	 (prec (car rest))
	 (ops (cdr rest)))
    (dolist (op ops)
      (let ((rule))
	;; Use the same symbols that pgqa-terminal-hash should already
	;; contain.
	(setq sym (gethash op op-hash))
	(if prec-nonterm
	    (setq rule (funcall create-func op sym prec expr-input
				prec-nonterm))
	  (setq rule (funcall create-func op sym prec expr-input)))
	(push rule result)))
    )
  result
  )

;; Construct a list of operator symbols for given group. We retrieve them from
;; the hash table because we've constructed most of the symbols
;; programmatically and want them to match wherever comparison takes place.
(defun pgqa-operator-group-symbols (group op-hash)
  (let* ((gsym (car group))
	 (rest (cdr group))
	 (prec (car rest))
	 (ops (cdr rest))
	 (result))
    (dolist (op ops result)
      (push (gethash op op-hash) result))
    result))

;; Keywords in plain format. New keywords should be added here.
;;
;; TODO Consider if strings are safer than symbols, in terms of conflict with
;; other elisp modules.
(defvar pgqa-keyword-symbols
  '(AS BY CASE DELETE ELSE END FROM FULL GROUP HAVING INNER INSERT INTO JOIN
       LATERAL LEFT LIMIT ON ORDER OUTER RIGHT UPDATE RETURNING SELECT SET
       THEN VALUES WHEN WHERE WITH))

(defvar-local pgqa-query-tree nil
  "Tree of the last successfully parsed query.")

(defvar pgqa-query-tree-buffer "*pgqa-query-tree-text*"
  "Name of buffer to which `pgqa-parse' function writes textual form of the
query tree.")

(defvar-local pgqa-parse-error nil
  "Has the last parsing ended up with an error?")

(defun pgqa-get-region-pos(region node start)
  "Retrieve start or end position from $regionN Wisent variable or from node,
whichever is available."
  (if noninteractive
      nil
    (let ((vec))
      (if region
	  (setq vec (car region))
	(setq vec (oref node region)))
      (elt vec (if start 0 1)))))


;; Wisent only seems to support the $region variable for simple non-terminals
;; (is the problem that it can't union multiple values of $region ?) so we
;; need to derive them where necessary. This function does so by retrieving
;; the start position from the first region and the end position from the
;; last one.
(defun pgqa-union-regions(region-1 node-1 region-2 node-2)
  (if noninteractive
      nil
    (vector
     (pgqa-get-region-pos region-1 node-1 t)
     (pgqa-get-region-pos region-2 node-2 nil))))

;; Get the region in vector format from a single nonterm.
(defun pgqa-get-region(region node)
  (if noninteractive
      nil
    (vector (pgqa-get-region-pos region node t)
	  (pgqa-get-region-pos region node nil))))

(defun pgqa-init-parser ()
  (setq pgqa-keyword-hash (make-hash-table :test 'equal))
  (let ((result pgqa-keyword-hash))
    (dolist (i pgqa-keyword-symbols result)
      (let ((s (format "%s" i)))

	;; Althouhgh Wisent would probably complain too, it's simple enought
	;; to check for duplicate keywords here.
	(if (gethash s result)
	    (error (format "Duplicate keyword: %s" s)))

	;; String is the key so we can lookup token values here, symbol is the
	;; value because parser expects symbols.
	(puthash s i result)))
    )

  ;; Initialize pgqa-max-operator-length.
  (dolist (op pgqa-all-operators)
    (if (string-match "\\s." op)
	(setq pgqa-max-operator-length
	      (max pgqa-max-operator-length (string-width op))))
    )

  (define-lex
    simple-lex
    "Lexer to provide input for SQL parser."
    semantic-lex-ignore-whitespace
    semantic-lex-ignore-newline
    semantic-lex-ignore-comments
    semantic-lex-open-paren
    semantic-lex-close-paren
    semantic-lex-number
    semantic-lex-newline
    semantic-lex-whitespace
    semantic-lex-symbol-or-keyword
    semantic-lex-string-sql
    semantic-lex-punctuation-multi
    semantic-lex-error)

  (let ((grammar-list)
	(automaton)
	(nonterm-assoc)
	(rule-sublist-1)
	(rule-sublist-2)
	(rule-sublist-3)
	(rule-sublist-4)
	(rule-sublist-5)
	(rule-sublist-6)
	(terminals)
	(expr-rules)
	(expr-restr-rules)
	(nonterm-expr)
	(nonterm-expr-restr))

    (setq terminals (append pgqa-keyword-symbols
			    pgqa-terminals-non-grouped
			    pgqa-char-terminals-non-grouped
			    '(NUMBER STRING SYMBOL)))

    ;; Initialize the hash in which tokenizer will look-up the terminal
    ;; symbols.
    (setq pgqa-terminal-hash (make-hash-table :test 'equal))
    (let ((result pgqa-terminal-hash))
      ;; Process the operators by groups.
      (dolist (group pgqa-operator-groups result)
	;; Omit precedence, not needed here.
	(let ((gsym (car group))
	      (ops (cdr (cdr group)))
	      (i 0)
	      (sym-str)
	      (sym))
	  (dolist (op ops result)
	    ;; Create unique symbol per operator.
	    (setq sym-str (format "%s_%.3d" (symbol-name gsym) i))
	    (setq sym (make-symbol sym-str))

	    (puthash op sym result)

	    ;; Also add it to the list of terminals.
	    (push sym terminals)

	    (setq i (1+ i)))))

      ;; Add symbols not contained in any group.
      (dolist (i pgqa-terminals-non-grouped result)
	(puthash (symbol-name i) i result))

      ;; Add characters not contained in any group.
      (dolist (i pgqa-char-terminals-non-grouped result)
	(puthash (char-to-string i) i result))
      )

    ;; Terminal associativity & precedence
    (setq nonterm-assoc
	  (list
	   '(left ?\;)
	   '(left ?,)

	   (append '(left)
		   (pgqa-operator-group-symbols
		    ;; OR
		    pgqa-operator-group-or pgqa-terminal-hash))

	   (append '(left)
		   ;; AND
		   (pgqa-operator-group-symbols
		    pgqa-operator-group-and pgqa-terminal-hash))

	   (append '(right)
		   ;; NOT
		   (pgqa-operator-group-symbols
		    pgqa-operator-group-not pgqa-terminal-hash))

	   (append '(nonassoc)
		   ;; IS, ISNULL, NOTNULL
		   (pgqa-operator-group-symbols
		    pgqa-operator-group-test pgqa-terminal-hash))

	   (append '(nonassoc)
		   ;; >, <, etc.
		   (pgqa-operator-group-symbols
		    pgqa-operator-group-cmp pgqa-terminal-hash))

	   (append '(nonassoc PREC-BETWEEN)
		   ;; LIKE, BETWEEN, IN, etc.
		   (pgqa-operator-group-symbols
		    pgqa-operator-group-like  pgqa-terminal-hash)

		   (pgqa-operator-group-symbols
		    pgqa-operator-group-like-special pgqa-terminal-hash))

	   ;; pg_operator catalog entries.
	   ;;
	   ;; unary postfix
	   (append '(nonassoc)
		   (pgqa-operator-group-symbols
		    (pgqa-operator-group-excl
		     pgqa-operator-group-cat-postfix pgqa-operator-group-cat-bin)
		    pgqa-terminal-hash))

	   ;; unary prefix
	   ;;
	   ;; If operator is both binary and unary, don't add it here
	   ;; again. It'd only cause Wisent warnings, but would have no impact
	   ;; on the actual parsing.
	   (append '(nonassoc)
		   (pgqa-operator-group-symbols
		    (pgqa-operator-group-excl
		     pgqa-operator-group-cat-prefix pgqa-operator-group-cat-bin)
		    pgqa-terminal-hash))

	   ;; binary
	   (append '(left)
		   (pgqa-operator-group-symbols
		    pgqa-operator-group-cat-bin pgqa-terminal-hash))

	   '(left ?+ ?-)

	   (append '(left ?*)
		   ;; /
		   (pgqa-operator-group-symbols
		    pgqa-operator-group-times pgqa-terminal-hash))

	   ;; In PG this is marked as right-associative, while documentation of
	   ;; Bison 2.7 declares it left-associative in examples. Perhaps the
	   ;; problem is that associativity is not applicable here at all - see
	   ;; chapter "5.3.3 Specifying precedence only" in the documentation of
	   ;; Bison 3.0.4.
	   '(nonassoc UMINUS)

	   ;; XXX PG core declares brackets as left-associative, but I have no
	   ;; idea in which situation the associativity is important.
	   '(nonassoc ?\[ ?\])
	   '(nonassoc ?\( ?\))

	   (append '(left)
		   ;; :: (cast operator)
		   (pgqa-operator-group-symbols
		    pgqa-operator-group-cast pgqa-terminal-hash))


	   '(left ?.)
	   )
	  )

    ;; Create rules for expressions. expr is a generic expression, expr-restr
    ;; is one that can be used as an argument of "... BETWEEN ... AND ..."
    ;; operator.
    ;;
    ;; The rules are added to the beginning of the list, so high precedences
    ;; first.
    ;;
    ;; TODO Reconsider division into sublists, e.g. aren't there too many
    ;; sublists?

    ;; The cast operator needs to be handled separately because its right
    ;; operand is not a generic expression.
    (let* ((group pgqa-operator-group-cast)
	   (gsym (car group))
	   (rest (cdr group))
	   (prec (car rest))
	   (ops (cdr rest))
	   ;; The pgqa-operator-group-cast group contains a single operator.
	   (op (car ops)))
      (push
	    (list
	     (list
	      'expr-restr (gethash
			   (nth 2 pgqa-operator-group-cast)
			   pgqa-terminal-hash) 'data-type)
	     (list 'make-instance
		   'pgqa-operator
		   :op op :args '(list $1 $3)
		   :prec prec
		   :region '(pgqa-union-regions $region1 $1
						$region3 $3)
		   :gui '(pgqa-gui-node
			  :region (car $region2)
			  :parent-kind 'operator)))
	    rule-sublist-1)
      )

    (setq rule-sublist-1
	  (pgqa-create-operator-rules
	   pgqa-operator-group-times rule-sublist-1 pgqa-terminal-hash
	   'pgqa-create-binop-expr-rule 'expr-restr))

    ;; Asterisk can also be used as wildcard in object names, so handle it
    ;; separate from the pgqa-operator-group-times group. However the
    ;; precedence must match pgqa-operator-group-times.
    (push (pgqa-create-binop-expr-rule "*" ?* pgqa-precedence-times
				       'expr-restr)
	  rule-sublist-1)

    ;; + and - can be used as unary operators, so they don't fit our concept of
    ;; groups. Create the rules separate.
    (push (pgqa-create-binop-expr-rule "+" ?+ pgqa-precedence-add
				       'expr-restr)
	  rule-sublist-1)
    (push (pgqa-create-binop-expr-rule "-" ?- pgqa-precedence-add
				       'expr-restr)
	  rule-sublist-1)

    (setq rule-sublist-1
	  (pgqa-create-operator-rules
	   ;; pg_operator - binary.
	   pgqa-operator-group-cat-bin rule-sublist-1 pgqa-terminal-hash
	   'pgqa-create-binop-expr-rule 'expr-restr))

    (setq rule-sublist-1
	  (pgqa-create-operator-rules
	   ;; pg_operator - unary prefix.
	   pgqa-operator-group-cat-prefix rule-sublist-1 pgqa-terminal-hash
	   'pgqa-create-prefix-unop-expr-rule 'expr-restr))

    (setq rule-sublist-1
	  (pgqa-create-operator-rules
	   ;; pg_operator - unary postfix.
	   pgqa-operator-group-cat-postfix rule-sublist-1 pgqa-terminal-hash
	   'pgqa-create-postfix-unop-expr-rule 'expr-restr))

    (setq rule-sublist-1
	  (pgqa-create-operator-rules
	   ;; LIKE, ...
	   pgqa-operator-group-like rule-sublist-1 pgqa-terminal-hash
	   'pgqa-create-binop-expr-rule 'expr-restr))

    ;; Handle the special case of BETWEEN operator.
    ;;
    ;; expr-restr must be used as input so that there are not shift/reduce
    ;; conflicts. For example, if the first argument was a logical AND
    ;; operator, it should have higher precedence than the following BETWEEN
    ;; (so that the argument is reduced before being passed to BETWEEN) but
    ;; BETWEEN has higher precedence than AND in general.
    ;;
    ;; XXX It's not clear to me why postgres only has the 2nd argument
    ;; restricted. Is that due to difference in conflict handling between
    ;; bison and wisent?
    (setq rule-sublist-2
	  (list
	   (list
	    ;; Pattern.
	    (list 'expr-restr
		  (gethash "BETWEEN" pgqa-terminal-hash)
		  'expr-restr
		  (gethash "AND" pgqa-terminal-hash)
		  'expr)

	    ;; XXX Is this necessary? (See also the occurrence in
	    ;; nonterm-assoc.)
	    [PREC-BETWEEN]

	    ;; Action
	    (list 'make-instance
		  pgqa-operator
		  :op "BETWEEN" :args '(list $1 $3 $5)
		  :prec pgqa-precedence-like
		  :region '(pgqa-union-regions $region1 $1
					       $region5 $5)

		  :gui '(list
			 ;; The BETWEEN keyword.
			 (pgqa-gui-node :region (car $region2)
					:parent-kind 'operator)
			 ;; The AND keyword.
			 (pgqa-gui-node :region (car $region4)
					:parent-kind 'operator))
		  )
	    )
	   )
	  )

    ;; IN and sublink rules must fall into expr-restr-rules so they can be
    ;; used as input of binary operators, etc. It does not seem matter to
    ;; which particular sublist we add them, as long as the sublist ends up in
    ;; expr-restr-rules.
    (push
     (pgqa-create-in-expr-rule 'query) rule-sublist-3)
    ;; TODO During analysis check that neither ALL nor ANY is at the top of
    ;; the expression tree.
    (push
     (pgqa-create-sublink-expr-rule "ALL" t) rule-sublist-3)
    (push
     (pgqa-create-sublink-expr-rule "ALL" nil) rule-sublist-3)
    (push
     (pgqa-create-sublink-expr-rule "ANY" t) rule-sublist-3)
    (push
     (pgqa-create-sublink-expr-rule "ANY" nil) rule-sublist-3)
    (push
     (pgqa-create-sublink-expr-rule "EXISTS" t) rule-sublist-3)

    ;; IN (expressin list) is actually not a sublink, but this seems to be the
    ;; best location for it in the rule list.
    (push
     (pgqa-create-in-expr-rule 'expr-list) rule-sublist-3)

    (setq rule-sublist-3
	  (pgqa-create-operator-rules
	   ;; >, <, etc.
	   pgqa-operator-group-cmp rule-sublist-3 pgqa-terminal-hash
	   'pgqa-create-binop-expr-rule 'expr-restr))

    ;; Start a new sub-list so that we can exclude the following rules from
    ;; expr-restr.
    (setq rule-sublist-4
          (pgqa-create-operator-rules
           ;; IS, ISNULL, NOTNULL
           pgqa-operator-group-test rule-sublist-4 pgqa-terminal-hash
           'pgqa-create-postfix-unop-expr-rule 'expr))

    (setq rule-sublist-4
          (pgqa-create-operator-rules
           ;; NOT
           pgqa-operator-group-not rule-sublist-4 pgqa-terminal-hash
           'pgqa-create-prefix-unop-expr-rule 'expr))

    (setq rule-sublist-4
	  (pgqa-create-operator-rules
	   ;; AND
	   pgqa-operator-group-and rule-sublist-4 pgqa-terminal-hash
	   'pgqa-create-binop-expr-rule 'expr))

    (setq rule-sublist-4
	  (pgqa-create-operator-rules
	   ;; OR
	   pgqa-operator-group-or rule-sublist-4 pgqa-terminal-hash
	   'pgqa-create-binop-expr-rule 'expr))

    ;; TODO Create a group for these as well, and possibly replace
    ;; rule-sublist-1 and rule-sublist-2 with a single list. (The API was not
    ;; generic enough when this part was being implemented.)
    (push (pgqa-create-prefix-unop-expr-rule "+" ?+ pgqa-precedence-uminus
					     'expr-restr '[UMINUS])
	  rule-sublist-5)
    (push (pgqa-create-prefix-unop-expr-rule "-" ?- pgqa-precedence-uminus
					     'expr-restr '[UMINUS])
	  rule-sublist-5)

    (setq rule-sublist-6
	  '(
	    ((NUMBER)
	     (make-instance 'pgqa-number :value $1
			    :region (pgqa-get-region $region1 $1))
	     )

	    ((STRING)
	     (make-instance 'pgqa-string :value $1
			    :region (pgqa-get-region $region1 $1))
	     )

	    ((sql-object)
	     $1
	     )
	    )
	  )

    ;; CASE expression.
    (push
     '(
       ;; Pattern.
       (case-expr-header case-expr-branches ELSE expr END)

       ;; Action
       ;;
       ;; header is a 2-element list containing the argument (i.e. the
       ;; expression following the CASE keyword or nil if there's no argument)
       ;; and region of the CASE keyword.
       (let ((header $1))
	 (make-instance
	  'pgqa-case
	  :arg (car header)
	  :branches $2
	  :else $4
	  :region (pgqa-union-regions (cdr header) nil $region5 $5)
	  )
	 )
       )
     rule-sublist-6)

    (push
     '(
       ;; Pattern.
       (case-expr-header case-expr-branches END)

       ;; Action
       (let ((header $1))
	 (make-instance
	  'pgqa-case
	  :arg (car header)
	  :branches $2
	  :region (pgqa-union-regions (cdr header) nil $region3 $3)
	  )
	 )
       )
     rule-sublist-6)

    (setq expr-restr-rules
	  (seq-concatenate
	   'list

	   rule-sublist-1
	   rule-sublist-3
	   rule-sublist-5
	   rule-sublist-6

	   ;; Function expression.
	   '(
	     ;; It seems better to use sql-object and eliminate the
	     ;; inappropriate cases during analysis than to define another,
	     ;; very similar non-terminal.
	     ((sql-object ?\( expr-list ?\))
	      (make-instance 'pgqa-func-call
	     		     :name $1
	     		     :args $3
	     		     :region (pgqa-union-regions $region1 $1
							 $region4 $4)
			     :gui (list
				   ;; The function name.
				   (make-instance
				    pgqa-gui-node
				    :region (car $region1)
				    :parent-kind 'func-call)
				   ;; Left parenthesis.
				   (make-instance
				    pgqa-gui-node
				    :region (car $region2)
				    :parent-kind 'func-call)
				   ;; Right parenthesis.
				   (make-instance
				    pgqa-gui-node
				    :region (car $region4)
				    :parent-kind 'func-call)))
	      )

	     ((sql-object ?\( ?\))
	      (make-instance 'pgqa-func-call
			     :name $1
			     :args nil
			     :region (pgqa-union-regions $region1 $1
							 $region3 $3)
			     :gui (list
				   ;; The function name.
				   (make-instance
				    pgqa-gui-node
				    :region (car $region1)
				    :parent-kind 'func-call)
				   ;; Left parenthesis.
				   (make-instance
				    pgqa-gui-node
				    :region (car $region2)
				    :parent-kind 'func-call)
				   ;; Right parenthesis.
				   (make-instance
				    pgqa-gui-node
				    :region (car $region3)
				    :parent-kind 'func-call)))
	      )
	     )

	   ;; Single expression parenthesized or a row expression.
	   '(
	     ((?\( expr-list ?\))
	      (let ((l $2))
		(oset l region (pgqa-union-regions $region1 $1 $region3 $3))
		l)
	      )
	     )
	   )
	  )

    (setq nonterm-expr-restr
	  (cons 'expr-restr expr-restr-rules))

    ;; The rules not present in expr-restr-rules.
    ;;
    ;; (The expr-restr rule does not include logical operators because these
    ;; make no sense as arguments of "BETWEEN ... AND ...".)
    (setq expr-rules
	  (seq-concatenate
	   'list

	   rule-sublist-4
	   rule-sublist-2
	   )
	  )

    ;; Generic expression includes everything that matches expr-restr as well
    ;; as logical operators and "BETWEEN ... AND ...". Thus the logical
    ;; operators can accept any expressions, not only expr-restr.
    (setq nonterm-expr (append '(expr ((expr-restr))) expr-rules))

    (setq grammar-list
	  (append
	   '(
	     ;; For terminals we've constructed terminals list which we'll
	     ;; eventually cons to the list beginning. The other elements are
	     ;; literals.
	     ;;
	     ;; Likewise, we'll cons separately constructed list
	     ;; nonterm-assoc that specifies associativity of non-terminal
	     ;; symbols.

	     ;; Non-terminals.
	     (input
	      ((query)
	       $1)

	      ((query ?\;)
	       (let ((q $1))
		 (oset q region (pgqa-union-regions nil q $region2 nil))
		 q)
	       )
	      )

	     (query
	      ((select-query)
	       $1)

	      ((insert-query)
	       $1)

	      ((update-query)
	       $1)
	      )

	     (insert-query
	      ((INSERT INTO insert-table-expr select-query)
	       (make-instance 'pgqa-query :kind "INSERT"
			      :insert-table-expr $3
			      :insert-input $4
			      :region (pgqa-union-regions
				       $region1 nil nil $4))
	       )
	      )

	     (insert-table-expr
	      ((sql-object)
	       (list $1))

	      ((sql-object ?\( insert-col-list ?\) )
	       (list $1 $3))
	      )

	     (insert-col-list
	      ((insert-col-list-entry)
	       (make-instance 'pgqa-node-list
			      :args (list $1)
			      :prec pgqa-precedence-comma
			      :region (pgqa-get-region $region1 nil))
	       )

	      ((insert-col-list ?, insert-col-list-entry)
	       (let* ((nl $1))
		 (oset nl args (append (oref $1 args) (list $3)))
		 (oset nl region (pgqa-union-regions nil nl nil $3))
		 nl)
	       )
	      )

	     (insert-col-list-entry
	      ((SYMBOL)
	       (make-instance 'pgqa-obj
			      :args (list $1)
			      :region (pgqa-get-region $region1 nil))))

	     (select-query
	      ((select-expr)
	       (make-instance 'pgqa-query :kind "SELECT"
			      ;; $1 should be instance of pgqa-expr, with
			      ;; comma operator as the single arg.
			      :target-expr (car (oref $1 args))
			      :region (pgqa-get-region $region1 $1))
	       )

	      ((select-expr from-expr)
	       (make-instance 'pgqa-query :kind "SELECT"
			      :target-expr (car (oref $1 args))
			      :from-expr $2
			      :region (pgqa-union-regions nil $1 nil $2))
	       )

	      ((select-expr from-expr group-having-sort-part)
	       (make-instance 'pgqa-query :kind "SELECT"
			      :target-expr (car (oref $1 args))
			      :from-expr $2
			      :group-having-sort-part $3
			      :region (pgqa-union-regions nil $1 nil $3))
	       )
	      )

	     (update-query
	      ((update-expr update-set-expr)
	       (make-instance 'pgqa-query :kind "UPDATE"
			      ;; $2 should be pgqa-expr, having the targetlist
			      ;; as the single element of args.
			      :target-expr (car (oref $2 args))
			      ;; Likewise, $1 wraps the target table.
			      :target-table (car (oref $1 args))
			      :region (pgqa-union-regions nil $1 nil $2))
	       )

	      ((update-expr update-set-expr where-expr)
	       (let ((from-expr
		      (make-instance 'pgqa-from-expr
				     :from-list nil
				     :qual (car (oref $3 args))
				     :region (pgqa-get-region
					      nil $3))))
		 (make-instance 'pgqa-query :kind "UPDATE"
				:target-expr (car (oref $2 args))
				:target-table (car (oref $1 args))
				:from-expr from-expr
				:region (pgqa-union-regions nil $1 nil $3))
		 )
	       )

	      ((update-expr update-set-expr from-expr)
		 (make-instance 'pgqa-query :kind "UPDATE"
				:target-expr (car (oref $2 args))
				:target-table (car (oref $1 args))
				:from-expr $3
				:region (pgqa-union-regions nil $1 nil $3))
	       )
	      )

	     (select-expr
	      ((SELECT target-list)
	       (let* ((tl $2)
		      (args (oref tl :args))
		      (last (nth (1- (length args)) args)))
		 ;; Use pgqa-expr to transfer region info to the containing
		 ;; node.
		 (make-instance 'pgqa-expr
				:args (list tl) ;; `tl' is pgqa-target-list
						;; instance (comma).
				:region (pgqa-union-regions
					 $region1 nil nil last)))
	       )
	      )

	     (update-expr
	      ;; Since the table can have alias, let's accept from-list-entry
	      ;; now and check for illegal kinds during analysis.
	      ((UPDATE from-list-entry)
	       ;; Use pgqa-expr to transfer region info to the containing
	       ;; node.
	       (make-instance 'pgqa-expr
			      :args (list $2)
			      :region (pgqa-union-regions
				       $region1 nil nil $2))
	       )
	      )

	     ;; TODO During analysis, set precedence of the top level "=" of
	     ;; each list entry low enough (pgqa-precedence-comma, renamed to
	     ;; something more generic, or introduce new special value,
	     ;; e.g. pgqa-precedence-assign) so that the right side is not
	     ;; parenthesized.
	     (update-set-expr
	      ((SET target-list)
	       ;; TODO A macro that creates the instance for update-set-expr,
	       ;; select-expr and returning-expr. Maybe for where-expr too.
	       (let* ((tl $2)
		      (args (oref tl :args))
		      (last (nth (1- (length args)) args)))
		 (make-instance 'pgqa-expr
				:args (list tl)
				:region (pgqa-union-regions
					 $region1 nil nil last)))
	       )
	      )

	     (target-list
	      ((target-entry)
	       (make-instance 'pgqa-target-list
			      :args (list $1)
			      :region (pgqa-get-region $region1 $1))
	       )

	      ((target-list ?, target-entry)
	       (let* ((tl $1)
		      (args (oref tl args))
		      (first (car args)))
		 ;; Append a single-element list. If we appended just the
		 ;; element, it'd result in a "dotted list" and such cannot be
		 ;; iterated easily.
		 (oset tl args (append args (list $3)))
		 ;; Propagate the region info of list elements to the FROM
		 ;; expression as whole.
		 (oset tl region (pgqa-union-regions nil first nil $3))
		 tl)
	       )
	      )

	     (target-entry
	      ((expr)
	       (make-instance 'pgqa-target-entry :expr $1
			      :region (pgqa-get-region $region1 $1))
	       )

	      ((expr alias-common)
	       (make-instance 'pgqa-target-entry :expr $1
			      :alias $2
			      :region (pgqa-union-regions $region1 $1
							  $region2 $2))
	       )
	      )

	     (from-expr
	      ((FROM from-list)
	       (let* ((l $2)
		      (last (nth (1- (length l)) l)))
		 (make-instance 'pgqa-from-expr :from-list l
				;; Propagate the region info of list elements
				;; to the FROM expression as whole.
				:region (pgqa-union-regions $region1 nil
							    nil last))))

	      ((FROM from-list where-expr)
	       (let ((qual (car (oref $3 args))))
		 (make-instance 'pgqa-from-expr :from-list $2 :qual qual
				:region (pgqa-union-regions
					 $region1 nil nil $3))
		 )
	       )
	      )

	     (where-expr
	      ((WHERE expr)
	       ;; Use pgqa-expr to transfer region info to the containing node.
	       (make-instance 'pgqa-expr :args (list $2)
			     :region (pgqa-union-regions
				      $region1 nil nil $2))))

	     (from-list
	      ((from-list-entry)
	       (list $1)
	       )

	      ((from-list ?, from-list-entry)
	       ;; See target-list for comment about appending single-item list.
	       (append $1 (list $3))
	       )
	      )

	     (join-expr
	      ((from-list-entry join-op from-list-entry ON expr)
	       (make-instance 'pgqa-from-list-entry :args (list $1 $3)
			      :kind $2
			      :qual $5
			      :region (pgqa-union-regions $region1 $1
							  $region5 $5))
	       )

	      ((?\( join-expr ?\))
	       $2)
	      )

	     (join-op
	      ((JOIN)
	       ;; See the 'kind slot of pgqa-from-list-entry class.
	       nil
	       )

	      ((INNER JOIN)
	       nil
	       )

	      ((LEFT JOIN)
	       "left"
	       )

	      ((LEFT OUTER JOIN)
	       "left"
	       )

	      ((RIGHT JOIN)
	       "right"
	       )

	      ((RIGHT OUTER JOIN)
	       "right"
	       )

	      ((FULL JOIN)
	       "full"
	       )
	      )

	     (from-list-entry
	      ((join-expr)
	       $1)

	      ((?\( join-expr ?\) from-list-entry-alias)
	       (let ((j $2))
		 (oset j alias $4)
		 (oset j region
		       (pgqa-union-regions $region1 $1 $region2 $4))
		 j)
	       )

	      ((sql-object)
	       (make-instance 'pgqa-from-list-entry :kind "table"
			      :args (list $1)
			      :region (pgqa-get-region $region1 $1))
	       )

	      ((sql-object from-list-entry-alias)
	       (make-instance 'pgqa-from-list-entry :kind "table"
			      :args (list $1) :alias $2
			      :region (pgqa-union-regions $region1 $1
							  $region2 $2))
	       )

	      ;; Separate rules exist for a function in the FROM list. At
	      ;; least the alias (which can contain column list) makes it
	      ;; distinct from the function expression as defined in
	      ;; expr-rules. In fact, PG does require alias here, so the rules
	      ;; for function expressions would be useless.
	      ;;
	      ;; (Like with function expression, we need to check during
	      ;; analysis if the sql-object is acceptable, e.g. it's not a
	      ;; number or does not contain an asterisk.)
	      ((sql-object ?\( expr-list ?\) from-list-entry-alias)
	       (let* ((reg-fc (pgqa-union-regions $region1 $1 $region4 $4))
		      (fc (make-instance 'pgqa-func-call :name $1 :args $3
					 :region reg-fc
					 :gui (list
					       ;; The function name.
					       (make-instance
						'pgqa-gui-node
						:region (car $region1)
						:parent-kind 'func-call)
					       ;; Left parenthesis.
					       (make-instance
						'pgqa-gui-node
						:region (car $region2)
						:parent-kind 'func-call)
					       ;; Right parenthesis.
					       (make-instance
						'pgqa-gui-node
						:region (car $region4)
						:parent-kind 'func-call))))
		      (alias-expr $5))
		 (make-instance 'pgqa-from-list-entry :kind "function"
				:args (list fc)
				:alias alias-expr
				:region (pgqa-union-regions nil fc nil
							    alias-expr)))
	       )

	      ((sql-object ?\( ?\) from-list-entry-alias)
	       (let* ((reg-fc (pgqa-union-regions $region1 $1 $region3 $3))
		      (fc (make-instance 'pgqa-func-call :name $1 :args nil
					 :region reg-fc
					 :gui (list
					       ;; The function name.
					       (make-instance
						'pgqa-gui-node
						:region (car $region1)
						:parent-kind 'func-call)
					       ;; Left parenthesis.
					       (make-instance
						'pgqa-gui-node
						:region (car $region2)
						:parent-kind 'func-call)
					       ;; Right parenthesis.
					       (make-instance
						'pgqa-gui-node
						:region (car $region3)
						:parent-kind 'func-call)))))
		 (make-instance 'pgqa-from-list-entry :kind "function"
				:args (list fc)
				:alias $4
				:region (pgqa-union-regions nil fc nil $4)))
	       )

	      ;; XXX Should we allow a subquery w/o alias and error out during
	      ;; analysis? The error message generated by parser is not just
	      ;; user-friendly.
	      ((?\( query ?\) from-list-entry-alias)
	       (make-instance 'pgqa-from-list-entry :kind "query"
			      :args (list $2)
			      :alias $4
			      :region (pgqa-union-regions $region1 nil
							  nil $4))
	       )
	      )

	     (from-list-entry-alias
	      ((alias-common)
	       (make-instance 'pgqa-from-list-entry-alias
			      :name $1
			      :region (pgqa-get-region $region1 $1))
	       )

	      ((alias-common ?\( alias-args ?\))
	       (make-instance 'pgqa-from-list-entry-alias
			      :name $1
			      :cols $3
			      :region (pgqa-union-regions nil $1
							  $region4 nil))
	       )
	      )

	     ;; Alias of a target entry, or the common part of an alias of a
	     ;; FROM list entry.
	     (alias-common
	      ((SYMBOL)
	       (make-instance 'pgqa-alias
			      :name $1
			      :region (pgqa-get-region $region1 nil))
	       )

	      ((AS SYMBOL)
	       (make-instance 'pgqa-alias
			      :name $2
			      :region (pgqa-get-region $region2 nil))
	       )
	      )

	     ;; TODO During analysis check that 1. only function can have the
	     ;; data type specified, 2. for functions check whether PG allows
	     ;; only some columns to have the data type specified. If it does
	     ;; not, check that args of this alias follow the PG restrictions.
	     (alias-args
	      ((alias-arg)
	       (make-instance 'pgqa-node-list
			      :args (list $1)
			      :prec pgqa-precedence-comma
			      :region (pgqa-get-region nil $1))
	       )

	      ((alias-args ?, alias-arg)
	       (let* ((orig $1)
		      (args (oref orig args)))
		 (oset $1 args (append args (list $3)))
		 (oset $1 region
		       (pgqa-union-regions nil $1 nil $3))
		 $1)
	       )
	      )

	     (alias-arg
	      ((SYMBOL)
	       (make-instance 'pgqa-alias-arg
			      :var $1
			      :region (pgqa-get-region $region1 nil))
	       )

	      ((SYMBOL data-type)
	       (make-instance 'pgqa-alias-arg
			      :var $1
			      :datatype $2
			      :region (pgqa-union-regions $region1 nil
							  nil $2))
	       )
	      )

	     (group-having-sort-part
	      ((group-having-part)
	       (make-instance 'pgqa-group-having-sort-part
			      :group-having $1
			      :region (oref $1 region)))

	      ((group-having-part sort-clause)
	       (make-instance 'pgqa-group-having-sort-part
			      :group-having $1
			      :sort $2
			      :region (pgqa-union-regions
				       nil $1 nil $2)))

	      ((sort-clause)
	       (make-instance 'pgqa-group-having-sort-part
			      :sort $1
			      :region (oref $1 region))))

	     (group-having-part
	      ((group-clause)
	       (make-instance 'pgqa-group-having-part
			      :group $1
			      :region (oref $1 region))
	       )

	      ((group-clause having-clause)
	       (make-instance 'pgqa-group-having-part
			      :group $1
			      :having $2
			      :region (pgqa-union-regions
				       nil $1 nil $2))
	       )
	      )

	     (group-clause
	      ((GROUP BY sort-group-list)
	       (make-instance 'pgqa-group-clause
			      :expr $3 ;; $3 is pgqa-operator instance
			      :region (pgqa-union-regions
				       $region1 nil nil $3))
	       )
	      )

	     (having-clause
	      ((HAVING sort-group-list)
	       (make-instance 'pgqa-having-clause
			      :expr $2 ;; $3 is pgqa-target-list instance.
			      :region (pgqa-union-regions
				       $region1 nil nil $2))
	       )
	      )

	     (sort-clause
	      ((ORDER BY sort-group-list)
	       (make-instance 'pgqa-sort-clause
			      :expr $3 ;; $3 is pgqa-target-list instance
			      :region (pgqa-union-regions
				       $region1 nil nil $3))
	       )
	      )

	     (sort-group-list
	      ((expr-list)
	       ;; Turn the list of operators into a list of target entries so
	       ;; it's handled correctly by pgqa-dump (Here we refer to
	       ;; pgqa-clause-item-newline, which is currently applied only to
	       ;; instances of pgqa-target-entry and pgqa-from-list-entry
	       ;; class.)
	       ;;
	       ;; We could use target-list rule instead of expr-list, but that
	       ;; would let the parser accept invalid syntax and make
	       ;; consequent checks harder.
	       (let ((op-args (oref $1 args))
		     (args-new))
		 (dolist (arg op-args)
		   (let ((te))
		     (setq te
			   (make-instance 'pgqa-target-entry
					  :expr arg
					  :region (oref arg region)))
		     (setq args-new (append args-new (list te)))))

		 (make-instance 'pgqa-target-list
				:args args-new
				:region (oref $1 region))
		 )
	       )
	      )
	     )

	   ;; CASE expression components.
	   '(
	     (case-expr-header
	      ((CASE)
	       (list nil (pgqa-get-region $region1 $1)))

	      ((CASE expr)
	       (list $2 (pgqa-union-regions $region1 nil nil $2)))
	      )

	     (case-expr-branches
	      ((case-expr-branch)
	       (list $1))

	      ((case-expr-branches case-expr-branch)
	       (append $1 (list $2)))
	      )

	     (case-expr-branch
	      ((WHEN expr THEN expr)
	       (make-instance 'pgqa-case-branch
			      :args (list $2 $4)
			      :region (pgqa-union-regions
				       $region1 $1
				       $region4 $4))
	       )
	      )
	     )

	   '(
	     (expr-list
	      ((expr)
	       (make-instance 'pgqa-node-list
			      :args (list $1)
			      :prec pgqa-precedence-comma
			      :region (pgqa-get-region $region1 $1))
	       )

	      ((expr-list ?, expr)
	       (let* ((orig $1)
		      (args (oref orig args)))
		 (oset $1 args (append args (list $3)))
		 (oset $1 region
		       (pgqa-union-regions $region1 $1 $region3 $3))
		 $1)
	       )
	      )
	     )

	   (list nonterm-expr)

	   (list nonterm-expr-restr)

	   '(
	     (data-type
	      ((sql-object)
	       (make-instance 'pgqa-data-type
			      :args (list $1)
			      :region (pgqa-get-region $region1 $1)))

	      ;; This special case should not be treated using (sql-object
	      ;; sql-object) pattern because that would catch constructs like
	      ;; "sql-object::sql-object sql-object" where only the 2nd
	      ;; sql-object is actually the data type and the 3rd sql-object
	      ;; is an alias.
	      ((DOUBLE PRECISION)
	       (make-instance 'pgqa-data-type
			      :args (list
				     (make-instance 'pgqa-obj :args (list $1)
						    :region (pgqa-get-region
							     $region1 $1))
				     (make-instance 'pgqa-obj :args (list $2)
						    :region (pgqa-get-region
							     $region2 $2)))
			      :region (pgqa-union-regions $region1 $1
							  $region2 $2)))
	      )

	     (sql-object
	      ((SYMBOL)
	       (make-instance 'pgqa-obj :args (list $1)
			      :region (pgqa-get-region $region1 $1))
	       )

	      ((sql-object ?. SYMBOL)
	       (make-instance 'pgqa-obj
			      :args (append (oref $1 args) (list $3))
			      :region (pgqa-union-regions $region1 $1
							  $region3 $3))
	       )

	      ((?*)
	       (make-instance 'pgqa-obj :args (list $1)
			      :region (pgqa-get-region $region1 $1))
	       )

	      ((sql-object ?. ?*)
	       (make-instance 'pgqa-obj :args (append (oref $1 args) (list $3))
			      :region (pgqa-union-regions $region1 $1
							  $region3 $3))
	       )
	      )

	     ;; (error
	     ;;  (progn "Error"))
	     )
	   )
	  )

    (setq grammar-list
	  (cons nonterm-assoc grammar-list))

    ;; Now finish the grammar by adding the terminal symbols;
    (setq grammar-list (cons terminals grammar-list))

    (setq automaton (wisent-compile-grammar grammar-list))
    (setq pgqa-automaton automaton))
  )

;; This is the lexer function providing input for wisent parser.
(defun get-next-query-token ()
  (let ((tok)
	(kind)
	(pos)
	(value)
	(key)
	(result))
    (if (not (null query-tokens))
	(progn
	  (setq tok (pop query-tokens))
	  (setq kind (car tok))
	  (setq pos (cdr tok))
	  (setq start (car pos))
	  (setq end (cdr pos))
	  (setq value
		(buffer-substring-no-properties start end))
	  (setq result
		(list
		 (cond
		  ((and (eq kind 'symbol)
			(setq key (gethash (upcase value)
				       pgqa-keyword-hash nil))
			)
		   key)

		  ;; TODO Consider only assertion statement for the token
		  ;; kind, or removal of these conditions altogether.
		  ((and (or (eq kind 'punctuation) (eq kind 'symbol)
			    (eq kind 'open-paren) (eq kind 'close-paren))
			(setq key (gethash (upcase value) pgqa-terminal-hash nil)))
		   key)

		  ((eq kind 'number)
		   'NUMBER)

		  ;; Generic symbol (table / column name, etc.)
		  ((eq kind 'symbol)
		   'SYMBOL)

		  ((and (eq kind 'string)
			(string= (substring value 0 1) "\""))
		   'SYMBOL)

		  ((eq kind 'string)
		   'STRING)

		  (t (nth 0 tok)))
		 value (vector start end))))
      (setq result (list wisent-eoi-term)))
    result))

;; Move point to the symbol that caused the error.
(defun pgqa-parse-message (msg &rest args)
  (let ((positions (nth 2 wisent-input)))
    (if (= (length wisent-input) 1)
	(if (eq (car wisent-input) wisent-eoi-term)
	    (user-error "Unexpected end of input")
	  ;; This should not happen.
	  (error "Unrecognized parser state")))
    (goto-char (elt positions 0))
    (setq pgqa-parse-error t)
    ;; Replace the (generated) operator symbols with the appropriate strings.
    (maphash
     (lambda (op sym)
       (if (symbolp sym)
	   (setq msg (replace-regexp-in-string
		      (symbol-name sym)
		      (format "'%s'" op) msg))))
     pgqa-terminal-hash)

    (user-error "%s" msg))
)

(defun pgqa-parse (&optional text-only)
  "Parse the SQL query contained in the buffer and bind result to
`pgqa-query-tree' variable. If the variable already contained another tree,
it's replaced."
  (interactive)

  ;; Enforce the text-only mode if the buffer is not in pgqa-mode or if it's
  ;; in batch mode. User is not supposed to pass the text-only as a prefix
  ;; argument when calling the function interactively.
  (if (and (null text-only)
	   (or (null (equal major-mode 'pgqa-mode)) noninteractive))
      (setq text-only t))
  (pgqa-parse-common text-only)

  ;; Show the query tree if needed and possible.
  (when (and (null noninteractive)
	     (equal major-mode 'pgqa-mode))
    (get-buffer-create pgqa-query-tree-buffer)

    (let ((state))
      (setq state
	    (make-instance 'pgqa-dump-raw-state
			   :node-start 'pgqa-node-to-lisp-start
			   :node-end 'pgqa-node-to-lisp-end
			   :result ""))

      (pgqa-dump-raw pgqa-query-tree state 0)

      (with-current-buffer pgqa-query-tree-buffer
	(atomic-change-group
	  (erase-buffer)
	  (insert (oref state result))))))

  (let ((context)
	(problems)
	(nproblems)
	(query-buf (current-buffer)))
    ;; Perform query analysis.
    (setq context (make-instance 'pgqa-analyze-context))
    (pgqa-node-walk pgqa-query-tree 'pgqa-analyze-node context)
    (setq problems (oref context problems))
    (setq nproblems (length problems))

    ;; Make sure that the output buffer exists.
    (setq pgqa-analyze-buffer (get-buffer-create pgqa-analyze-buffer))

    ;; Display the errors / warnings.
    (with-current-buffer pgqa-analyze-buffer
      (atomic-change-group
	(setq buffer-read-only nil)
	(erase-buffer)
	(if (> nproblems 0)
	    (progn
	      (let ((button)
		    (pos)
		    (i 0))
		(dolist (p (oref context problems))
		  ;; Separate the message from the previous one.
		  (if (> i 0)
		      (insert "\n"))

		  (setq pos (point))
		  (insert (format "%s\n" (oref p message)))

		  (when (null noninteractive)
		    ;; Create a text button so that user can navigate to the
		    ;; related node by clicking on the problem text.
		    (setq button
			  (make-text-button pos (1- (point))))

		    ;; Set the location of the problem is available to the
		    ;; action function(s).
		    (button-put button 'node (oref p node))
		    (button-put button 'query-buffer query-buf)
		    ;; Mouse click should also lead to the problem location.
		    (button-put button 'follow-link t)

		    (button-put button 'action
				(lambda (button)
				  (let* ((node (button-get button 'node))
					 (region (oref node region))
					 (buf (button-get button
							  'query-buffer)))
				    ;; Point at the problem location.
				    (with-current-buffer buf
				      (switch-to-buffer-other-window
				       (current-buffer))
				      (goto-char (elt region 0)))
				    )
				  )
				)
		    )

		  ;; Get ready for the next message.
		  (setq pos (point))
		  (setq i (1+ i)))
		)
	      ;; Let user see the buffer.
	      (switch-to-buffer-other-window (current-buffer)))
	  (insert "No problems found"))
	;; Mark the buffer read-only so that user does not mess it up when
	;; hitting ENTER to navigate to the error locations.
	(setq buffer-read-only t))
      )

    ;; Do not let the processing continue, for whatever reason the function is
    ;; called.
    ;;
    ;; Actually not all problems identified during the analysis break query
    ;; formatting, however if we proceeded, then the links to the query text
    ;; would become invalid.
    (if (> nproblems  0)
	;; XXX In the batch mode, print out the contents of
	;; pgqa-analyze-buffer to standard output.
	(user-error "%d problem(s) found in the query" nproblems)))
)

;; text-only tells that no markers, faces, etc. should be added to the query.
(defun pgqa-parse-common (&optional text-only)
  "Parsing functionality used for both interactive and batch mode."
  (setq pgqa-parse-error nil)

  ;; Do cleaup if this is not the first parsing.
  (when pgqa-query-tree
    ;; User might explicitly reject the GUI after having created it earlier,
    ;; so text-only does not matter here.
    (pgqa-reset-query-faces pgqa-query-tree)

    ;; Umark SQL string insertions if there are any. XXX Consider adding
    ;; parse-only argument to this function to indicate that no formatting
    ;; will take place. In such a case we wouldn't have to remove the faces.
    (pgqa-reset-sql-string-insertion-face)

    ;; Always delete the GUI, to avoid memory leakage (especially with respect
    ;; to markers). Also regardless text-only.
    (pgqa-delete-query-gui)

    (setq pgqa-query-tree nil))

  (if (or (null pgqa-automaton) pgqa-parser-always-init)
      (pgqa-init-parser))

  ;; TODO Check this needs to be repeated. Currently it seems related to
  ;; erase-buffer, which we call from pgqa-deparse. Preferrably it should only
  ;; be called from pgqa-init-parser.
  (semantic-lex-init)

  (let ((result)
	(start)
	(end))

    ;; Initialize or update pgqa-last-region.
    (pgqa-set-region)

    ;; Get the start and end positions.
    (let ((m-start (car pgqa-last-region))
	  (m-end (car (cdr pgqa-last-region))))
      (setq start (marker-position m-start))
      (setq end (marker-position m-end)))

    (setq-local query-tokens (simple-lex start end)))

  (setq result
	(wisent-parse pgqa-automaton 'get-next-query-token
		      'pgqa-parse-message 'input))

  ;; Only update the existing tree if parsing did complete.
  (when (null pgqa-parse-error)
    ;; Flatten the nodes we only needed for parsing. Use the walker machinery
    ;; to ensure recursion into subqueries.
    (pgqa-node-walk result 'pgqa-flatten-query-tree nil)

    ;; TODO Reconsider placing of the atomic-change-group form so they are not
    ;; nested.
    ;;
    ;;(atomic-change-group
    (if (null text-only)
	(progn
	  (pgqa-setup-query-gui result nil)
	  (pgqa-set-query-faces result)
	  (pgqa-set-sql-string-insertion-face pgqa-sql-string-insertions))
      ;; Except for batch mode, the query should always have the markers
      ;; set. This is important so that we know at which position deparsing
      ;; should start.
      (if (null noninteractive)
	  (let* ((reg-vec (oref result region))
		 (reg-start (elt reg-vec 0))
		 (reg-end (elt reg-vec 1))
		 (m-start (make-marker))
		 (m-end (make-marker)))
	    ;; TODO Consider reusing the code we already have in
	    ;; pgqa-setup-node-gui.
	    (set-marker m-start reg-start)
	    (set-marker m-end reg-end)
	    (set-marker-insertion-type m-start t)
	    (set-marker-insertion-type m-end nil)
	    (oset result markers (vector m-start m-end))))
      )
    (setq pgqa-query-tree result))
  )

(defun pgqa-deparse (indent quoted)
  "Turn the tree stored in buffer-local variable `pgqa-query-tree' into text
and replace contents of the owning buffer with it.

INDENT tells how much should the query be indented. INDENT times `tab-width'
spaces are inserted in front of each line.

If QUOTED is non-nil, the query is quoted as an SQL string."

  (if (not pgqa-query-tree)
      (user-error "No query has been parsed so far."))

  (if (null tab-width)
      (error "tab-width should not be nil"))

  (let* ((state)
	 ;; Get the start and end position from region, markers are not
	 ;; guaranteed to exist at the moment.
	 (region (oref pgqa-query-tree region))
	 (start (elt region 0))
	 (end (elt region 1))

	 (init-col)
	 (init-pos)
	 (init-str)
	 (leading-whitespace nil)
	 (indent-estimate 0)
	 ;; Add markers and faces only to buffers in the pgqa mode and only if
	 ;; Emacs runs interactively.
	 (text-only (or (null (equal major-mode 'pgqa-mode)) noninteractive))
	 (query-start))

    ;; Markers and faces can exist if user called pgqa-parse and pgqa-deparse
    ;; individually.
    (pgqa-delete-query-gui)

    (save-excursion
      (goto-char start)
      (beginning-of-line)
      (setq init-col (- start (point)))
      (let ((line-start (point)))

	(setq query-start (+ (point) init-col))
	(setq init-str (buffer-substring line-start query-start))
	(setq init-str-width (string-width init-str))

	(if (null
	     ;; Match means that there's at least non-whitespace character int
	     ;; init-str.
	     (string-match "\\S-+" init-str))
	    ;; The initial part of the line is only whitespace, so ignore
	    ;; it. (We could delete only terminating whitespace and decrement
	    ;; init-col accordingly, but it's not clear what user exactly
	    ;; expects in such case.)
	    (progn
	      ;; The query starts on the first position of the line or is
	      ;; preceded by whitespace.
	      (setq leading-whitespace t)

	      ;; Estimate the indentation while init-str-width still contains
	      ;; tab-width characters per \t.
	      (setq indent-estimate (/ init-str-width tab-width))
	      ;; If the estimate is less than half of tab-width below the next
	      ;; position, align it to that position.
	      (if (> (- init-str-width (* indent-estimate tab-width))
		     (/ tab-width 2))
		  (setq indent-estimate (1+ indent-estimate)))
	      )

	  ;; The first line contains non-whitespace characters, so we won't
	  ;; adjust init-col, but still need indent-estimate for the following
	  ;; rows. Unlike the whitespace case, do not try to match the
	  ;; indentation of the first row by adding extra \t - the first line
	  ;; probably shouldn't start at lower position than the next one(s).
	  (setq indent-estimate (/ init-str-width tab-width)))

	(if (and tab-width (> tab-width 1))
	    ;; init-str-width is the number of characters we need to delete,
	    ;; so count each \t exacly once.
	    (setq init-str-width
		  (- init-str-width (*
				     (how-many "\\\t" line-start
					       query-start)
				     (- tab-width 1))))
	  )
	)
      )

    ;; Move query start to the line start.
    (setq start (- start init-str-width))

    (if (null indent)
	(setq indent indent-estimate))

    (if leading-whitespace
	;; The leading whitespace will be removed from the first line. Only
	;; indent should be applied, no additional offset.
	(setq init-col 0)

      ;; The leading (non-whitespace) string will remain on the first line,
      ;; but make sure only init-col is applied to the first line (no
      ;; indentation).
      (if (and indent (> indent 0))
	    (setq init-col (- init-col (* indent tab-width)))))

    ;; indent shouldn't be nil for the next use.
    (unless indent
      (setq indent 0))


    ;; init-pos is buffer position the deparsing starts at.
    ;;
    ;; nil value of :buffer-pos indicates that regions should not be set
    ;; during deparsing.
    (if (null text-only)
	(let* ((markers (oref pgqa-query-tree markers))
	       (m-start (elt markers 0)))
	  ;; Find the beginning of the line the deparsing will start at.
	  (save-excursion
	    (goto-char m-start)
	    (beginning-of-line)
	    (setq init-pos (point)))

	  ;; Account for indentation and additional offset representing
	  ;; non-whitespace characters.
	  (setq init-pos (+
			  init-pos
			  (+ (* indent tab-width) init-col))))
      )

    (setq state (pgqa-init-deparse-state indent init-col
					 (null leading-whitespace)
					 init-pos))

    ;; The leading non-whitespace string replaces the indentation.
    (if (null leading-whitespace)
	(oset state result init-str))

    ;; XXX Should we adjust `init-col' / `init-pos' fields of the state?
    (if quoted
	(oset state result (concat (oref state result) "'")))

    (atomic-change-group
      ;; The dump should also be in the atomic block, because of marker
      ;; changes.
      ;;
      ;; 0 is passed for indent, as the base indentation of the query is
      ;; contained in (oref state indent).
      ;;
      ;; if user expects SQL string, pass the context containing the last SQL
      ;; insertion seen. pgqa-dump-maybe-insertion can adjust it so that the
      ;; information is available for other nodes.
      (pgqa-dump pgqa-query-tree state 0
		 (if quoted (make-instance 'pgqa-string-to-query-context)))

      (delete-region start end)

      (save-excursion
	(goto-char start)

	(let ((result (oref state result))
	      (res-end))
	  (if quoted
	      (progn
		(if quoted
		    (setq result (concat (oref state result) "'")))

		;; If the last insertion is not followed by another part of
		;; the query and if the query does not end with a semicolon,
		;; the query string ends with " || ''". It's easier to remove
		;; this part now than to have `pgqa-dump' pay attention.
		(setq res-end (string-match " || ''\\'" result))
		(if res-end
		    (setq result (substring result 0 res-end)))))
	  (insert result))

	;; The GUI is not appropriate outside the PGQA mode. Neither does it
	;; make sense if the whole output should be an SQL string (string has
	;; its own face in the PGQA mode).
	(when (null (or text-only quoted))
	  ;; Add markers and faces. (Deletion performed unconditionally above
	  ;; as we have no information if the existing buffer contents
	  ;; contained those objects.)
	  ;;
	  ;; The initial whitespace is not to be included in the node
	  ;; markers. (That whitespace would be too hard to skip during
	  ;; deparsing.)
	  (pgqa-setup-query-gui pgqa-query-tree t)

	  ;; Add faces. (Cleanup not needed -- the query string was created
	  ;; from scratch.)
	  (pgqa-set-query-faces pgqa-query-tree))
	)
      )
    )
  )

(defun pgqa-deparse-batch (&optional indent)
  "Deparse query in batch mode"
  (unless indent
    (setq indent 0))
  (setq state (pgqa-init-deparse-state indent 0 t nil))
  (pgqa-dump pgqa-query-tree state 0 nil)
  state)

(provide 'pgqa-parser)
