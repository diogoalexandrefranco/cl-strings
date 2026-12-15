;;; -*- mode: lisp; encoding: (utf-8) -*-

(in-package :cl-strings)

(defvar *blank-chars* '(#\Space #\Newline #\Backspace #\Tab
                        #\Linefeed #\Page #\Return #\Rubout))

(defun starts-with (string prefix &key (ignore-case nil))
  "Returns true if \"string\"'s first characters are equal to \"prefix\"."
  (check-type string (or null string))
  (check-type prefix (or null string))
  (when (and string prefix)
    (let ((prefix-len (length prefix))
          (string-len (length string)))
      (when (>= string-len prefix-len)
        (funcall (if ignore-case #'string-equal #'string=)
                 string prefix :start1 0 :end1 prefix-len)))))

(defun ends-with (string suffix &key (ignore-case nil))
  "Returns true if \"string\"'s last characters are equal to \"suffix\"."
  (check-type string (or null string))
  (check-type suffix (or null string))
  (when (and string suffix)
    (let ((suffix-len (length suffix))
          (string-len (length string)))
      (when (>= string-len suffix-len)
        (funcall (if ignore-case #'string-equal #'string=)
                 string suffix :start1 (- string-len suffix-len))))))

(defun shorten (string len &key (truncate-string "..."))
  "If \"string\"'s length is greater than \"len\", cut it to \"len\"
  characters and append \"truncate-string\" (which defaults to \"...\",
  and can be nil or the empty string)."
  (check-type string (or null string))
  (check-type len (integer 0 *))
  (check-type truncate-string (or null string))
  (let ((string-len (length string)))
    (if (<= string-len len)
        string
        (concatenate 'string (subseq string 0 len)
                     truncate-string))))

(defun repeat (string count &key (separator ""))
  "Repeats a given string \"count\" number of times"
  (check-type count integer)
  (if (> count 0)
      (with-output-to-string (stream)
        (write-string string stream)
        (dotimes (i (1- count))
          (write-string separator stream)
          (write-string string stream)))
      ""))

(defun join (lst &key (separator ""))
  "Joins a list of strings (or other objects) in a string,
  delimited by \"separator\""
  (check-type lst list)
  (check-type separator string)
  (if lst
    (with-output-to-string (stream)
      (princ (first lst) stream)
      (dolist (el (rest lst))
        (write-string separator stream)
        (princ el stream)))
    ""))

(defun replace-all (string part replacement &key (ignore-case nil) (count nil))
  "Returns a new string in which all the occurrences of \"part\" in \"string\"
  are replaced with \"replacement\". When \"count\" is provided, at most
  \"count\" occurrences are replaced."
  (check-type string string)
  (check-type part string)
  (check-type replacement string)
  (check-type count (or null integer))
  (if (or (string= part "") (and count (<= count 0)))
      string
      (with-output-to-string (out)
        (loop with part-length = (length part)
              for replaced = 0 then (1+ replaced)
              for old-pos = 0 then (+ pos part-length)
              for pos = (when (or (null count) (< replaced count))
                          (search part string
                                  :start2 old-pos
                                  :test (if ignore-case #'char-equal #'char=)))
              do (write-string string out
                               :start old-pos
                               :end (or pos (length string)))
              when pos do (write-string replacement out)
              while pos))))

(defun chars (string)
  "Returns a list with the chars in \"string\""
  (loop for c across string
    collect c))

(defun split (string &rest args)
  "Returns a list of substrings of \"string\" divided by \"separator\"
  (defaults to #\\Space). \"separator\" can be a string or a character.
  Accepts an optional :ignore-case keyword argument.
  Note: Two consecutive separators will be seen as if there were an
  empty string between them."
  (check-type string string)
  (let ((separator #\space)
        (ignore-case nil))
    (when args
      (let ((rest-args args))
        (unless (eq (first rest-args) :ignore-case)
          (setf separator (pop rest-args)))
        (destructuring-bind (&key ((:ignore-case ic) nil)) rest-args
          (setf ignore-case ic))))
    (labels ((%split-by-char (string separator)
               (loop for i = 0 then (1+ j)
                     as j = (position separator string :start i
                                      :test (if ignore-case #'char-equal #'char=))
                     collect (subseq string i j)
                     while j))
             (%split-by-str (string separator)
               (loop for i = 0 then (+ j (length separator))
                     as j = (search separator string :start2 i
                                    :test (if ignore-case #'char-equal #'char=))
                     collect (subseq string i j)
                     while j)))
      (cond ((characterp separator)
             (%split-by-char string separator))
            ((stringp separator)
             (if (string= separator "")
                 (chars string)
                 (%split-by-str string separator)))
            (t (error 'type-error :datum separator :expected-type '(or character string)))))))

(defun chop (string step)
  "Returns a list with parts of \"string\", each with
  length \"step\", except for the last one which might
  have a length smaller than \"step\"."
  (check-type string string)
  (check-type step integer)
  (if (> step 0)
    (let ((string-len (length string)))
      (loop for i = 0 then (+ i step)
            for j = step then (+ j step)
          collect (subseq string i (if (> j string-len)
                                    string-len
                                    j))
          while (< j string-len)))
    (list string)))

(defun toggle-case (string)
  "Changes the case of each character in \"string\""
  (check-type string string)
  (with-output-to-string (stream)
    (loop for c across string do
      (if (upper-case-p c)
          (write-char (char-downcase c) stream)
          (write-char (char-upcase c) stream)))))

(defun format-number (number &key (precision 0) (decimal-separator ".") (order-separator ","))
  "Converts a real number to a string, with \"precision\" fractional digits."
  (check-type number real)
  (check-type precision integer)
  (when (< precision 0)
    (error 'simple-type-error :format-control "Precision should be 0 or higher."))
  (unless (and (or (stringp decimal-separator) (characterp decimal-separator))
               (or (stringp order-separator) (characterp order-separator) (null order-separator)))
    (error 'simple-type-error :format-control
           "decimal-separator and order-separator should both be characters or strings."))
  (labels ((%decimal-rational (n)
             (if (not (floatp n))
                 (abs n)
                 (let* ((float-type (type-of n))
                        (float-format (if (consp float-type) (first float-type) float-type))
                        (str (let ((*read-default-float-format* float-format)
                                   (*print-base* 10)
                                   (*print-readably* nil))
                               (prin1-to-string (abs n))))
                        (exp-pos (position-if #'alpha-char-p str))
                        (mantissa (subseq str 0 exp-pos))
                        (exponent (if exp-pos (parse-integer str :start (1+ exp-pos)) 0))
                        (dot (position #\. mantissa))
                        (int-digits (subseq mantissa 0 dot))
                        (frac-digits (if dot (subseq mantissa (1+ dot)) "")))
                   (* (+ (if (string= int-digits "") 0 (parse-integer int-digits))
                         (if (string= frac-digits "")
                             0
                             (/ (parse-integer frac-digits) (expt 10 (length frac-digits)))))
                      (expt 10 exponent)))))
           (%round-half-away-from-zero (x)
             (floor (+ x 1/2))))
    (let* ((scale (expt 10 precision))
           (scaled (%round-half-away-from-zero (* (%decimal-rational number) scale)))
           (negative (and (minusp number) (plusp scaled))))
      (multiple-value-bind (int-val frac-val) (floor scaled scale)
        (let* ((int-formatted (if (or (null order-separator)
                                      (and (stringp order-separator)
                                           (string= order-separator "")))
                                  (format nil "~D" int-val)
                                  (format nil "~,,v,3:D"
                                          (if (characterp order-separator)
                                              order-separator
                                              (char order-separator 0))
                                          int-val)))
               (integer-part (if negative
                                 (concatenate 'string "-" int-formatted)
                                 int-formatted)))
          (if (> precision 0)
              (concatenate 'string
                           integer-part
                           (if (characterp decimal-separator)
                               (string decimal-separator)
                               decimal-separator)
                           (format nil "~v,'0D" precision frac-val))
              integer-part))))))

(defun parse-number (number-str &key (decimal-separator #\.) (order-separator nil))
  "Parses number-str without using the reader, returning the equivalent number."
  (check-type number-str string)
  (unless (or (characterp decimal-separator)
              (and (stringp decimal-separator) (= (length decimal-separator) 1)))
    (error 'simple-type-error
           :format-control "decimal-separator should be a character or a single-character string."))
  (unless (or (null order-separator)
              (characterp order-separator)
              (and (stringp order-separator) (<= (length order-separator) 1)))
    (error 'simple-type-error
           :format-control "order-separator should be nil, a character, or a single-character string."))
  (when (string= number-str "")
    (error 'parse-error))
  (let ((separator (if (stringp decimal-separator)
                       (char decimal-separator 0)
                       decimal-separator))
        (order-sep (cond ((characterp order-separator) order-separator)
                         ((and (stringp order-separator) (= (length order-separator) 1))
                          (char order-separator 0))
                         (t nil))))
    (labels ((%clean-digits (str allow-order-sep)
               (with-output-to-string (out)
                 (loop for c across str do
                   (cond ((digit-char-p c) (write-char c out))
                         ((and allow-order-sep order-sep (char= c order-sep)))
                         (t (error 'parse-error))))))
             (%parse-uint (str &optional (allow-order-sep t))
               (let ((digits (%clean-digits str allow-order-sep)))
                 (when (string= digits "")
                   (error 'parse-error))
                 (nth-value 0 (parse-integer digits))))
             (%parse-float (int-part decimal-part)
               (let ((int-digits (%clean-digits int-part t))
                     (dec-digits (%clean-digits decimal-part nil)))
                 (when (and (string= int-digits "") (string= dec-digits ""))
                   (error 'parse-error))
                 (let ((int-val (if (string= int-digits "") 0 (parse-integer int-digits)))
                       (dec-val (if (string= dec-digits "") 0 (parse-integer dec-digits))))
                   (float (+ int-val (/ dec-val (expt 10 (length dec-digits))))))))
             (%parse-exp (coeff-str exponent-str coeff-separator)
               (when (or (string= coeff-str "") (string= exponent-str ""))
                 (error 'parse-error))
               (let* ((exp-first (char exponent-str 0))
                      (exp-sign (cond ((char= exp-first #\-) -1)
                                      ((char= exp-first #\+) 1)
                                      (t nil)))
                      (exp-digits (if exp-sign (subseq exponent-str 1) exponent-str))
                      (exponent-part (expt 10 (* (or exp-sign 1)
                                                 (%parse-uint exp-digits nil)))))
                 (if coeff-separator
                     (* (%parse-float (subseq coeff-str 0 coeff-separator)
                                      (subseq coeff-str (1+ coeff-separator)))
                        exponent-part)
                     (* (%parse-uint coeff-str t) exponent-part))))
             (%parse-div (numerator denominator)
               (/ (%parse-uint numerator t) (%parse-uint denominator t)))
             (%parse-positive (str)
               (when (string= str "")
                 (error 'parse-error))
               (let ((separator-pos (position separator str))
                     (exponential-pos (position #\e str :test #'char-equal))
                     (divisor-pos (position #\/ str)))
                 (cond ((and separator-pos (not exponential-pos) (not divisor-pos))
                        (%parse-float (subseq str 0 separator-pos)
                                      (subseq str (1+ separator-pos))))
                       ((and exponential-pos (not divisor-pos))
                        (%parse-exp (subseq str 0 exponential-pos)
                                    (subseq str (1+ exponential-pos))
                                    (when (and separator-pos (< separator-pos exponential-pos))
                                      separator-pos)))
                       ((and divisor-pos (not exponential-pos) (not separator-pos))
                        (%parse-div (subseq str 0 divisor-pos)
                                    (subseq str (1+ divisor-pos))))
                       ((and (not separator-pos) (not exponential-pos) (not divisor-pos))
                        (%parse-uint str t))
                       (t (error 'parse-error))))))
      (let ((first-char (char number-str 0)))
        (cond ((char= first-char #\-)
               (* -1 (%parse-positive (subseq number-str 1))))
              ((char= first-char #\+)
               (%parse-positive (subseq number-str 1)))
              (t
               (%parse-positive number-str)))))))

(defun clean-diacritics (string)
  "Returns a string with the diacritics replaced by their closest ASCII equivalents."
  (let ((from "ąàáäâãåæăćčĉęèéëêěĝĥìíïîĵłľńňñòóöőôõðøřśșşšŝťțţŭùúüűûůÿýçżźžĄÀÁÄÂÃÅÆĂĆČĈĘÈÉËÊĚĜĤÌÍÏÎĴŁĽŃŇÑÒÓÖŐÔÕÐØŘŚȘŞŠŜŤȚŢŬÙÚÜŰÛŮŸÝÇŻŹŽ")
        (to   "aaaaaaaaaccceeeeeeghiiiijllnnnoooooodorssssstttuuuuuuuyyczzzAAAAAAAAACCCEEEEEEGHIIIIJLLNNNOOOOOODORSSSSSTTTUUUUUUUYYCZZZ"))
    (map 'string #'(lambda (x)
                     (let ((pos (position x from)))
                       (if pos
                           (char to pos)
                           x)))
         string)))

(defun clean (string &key (char #\space))
  "Returns a trimmed string with multiple spaces replaced by one"
  (check-type string string)
  (check-type char character)
  (let ((trimmed (string-trim (string char) string))
        (char-found nil))
    (with-output-to-string (stream)
      (loop for c across trimmed do
        (if (char= c char)
            (when (not char-found)
                  (write-char c stream)
                  (setq char-found t))
            (progn
              (if char-found (setf char-found nil))
              (write-char c stream)))))))

(defun trim (string &key (char-bag *blank-chars*))
  "Returns a substring of \"string\" with all characters in \"char-bag\"
  stripped off the beginning and end. \"char-bag\" defaults to
  *blank-chars* and can be a character or a sequence of characters."
  (check-type string string)
  (check-type char-bag (or character sequence))
  (string-trim (if (characterp char-bag) (string char-bag) char-bag) string))

(defun trim-left (string &key (char-bag *blank-chars*))
  "Returns a substring of \"string\" with all characters in \"char-bag\"
  stripped off the beginning. \"char-bag\" defaults to *blank-chars*
  and can be a character or a sequence of characters."
  (check-type string string)
  (check-type char-bag (or character sequence))
  (string-left-trim (if (characterp char-bag) (string char-bag) char-bag) string))

(defun trim-right (string &key (char-bag *blank-chars*))
  "Returns a substring of \"string\" with all characters in \"char-bag\"
  stripped off the end. \"char-bag\" defaults to *blank-chars*
  and can be a character or a sequence of characters."
  (check-type string string)
  (check-type char-bag (or character sequence))
  (string-right-trim (if (characterp char-bag) (string char-bag) char-bag) string))

(defun insert (string original &key (position nil))
  "Returns a string consisting of \"original\" with \"string\" inserted
  at \"position\". If \"position\" is nil or omitted, \"string\" is
  appended to the end of \"original\"."
  (check-type original string)
  (check-type string string)
  (let ((pos (or position (length original))))
    (check-type pos integer)
    (when (not (<= 0 pos (length original)))
      (error 'simple-type-error :format-control "Position out of bounds."))
    (concatenate 'string (subseq original 0 pos)
                         string
                         (subseq original pos))))

(defun camel-case (string &key (delimiter #\space))
  "Returns a string which concatenates every word separated by a space
  (or a specified delimiter), and upcases every first letter
  except for the first word of the string."
  (check-type string string)
  (unless (or (characterp delimiter) (stringp delimiter))
    (error 'simple-type-error
           :format-control "delimiter should be a character or a string."))
  (let* ((trimmed (string-trim *blank-chars* string))
         (words (remove-if #'(lambda (w) (zerop (length w)))
                           (if (and (stringp delimiter) (string= delimiter ""))
                               (list trimmed)
                               (split trimmed delimiter)))))
    (with-output-to-string (stream)
      (when words
        (write-char (char (first words) 0) stream)
        (write-string (string-downcase (subseq (first words) 1)) stream)
        (loop for word in (rest words) do
          (write-char (char-upcase (char word 0)) stream)
          (write-string (string-downcase (subseq word 1)) stream))))))

(defun snake-case (string &key (delimiter #\space))
  "Returns a string with every space (or a specified delimiter)
  replaced by an underscore, and downcased, except for the first letter."
  (check-type string string)
  (unless (or (characterp delimiter) (stringp delimiter))
    (error 'simple-type-error
           :format-control "delimiter should be a character or a string."))
  (let* ((trimmed (string-trim *blank-chars* string))
         (words (remove-if #'(lambda (w) (zerop (length w)))
                           (if (and (stringp delimiter) (string= delimiter ""))
                               (list trimmed)
                               (split trimmed delimiter)))))
    (with-output-to-string (stream)
      (when words
        (write-char (char (first words) 0) stream)
        (write-string (string-downcase (subseq (first words) 1)) stream)
        (loop for word in (rest words) do
          (write-char #\_ stream)
          (write-string (string-downcase word) stream))))))

(defun kebab-case (string &key (delimiter #\space))
  "Returns a string with every space (or a specified char)
  replaced by a hyphen, and every character lower cased."
  (check-type string string)
  (unless (or (characterp delimiter) (stringp delimiter))
    (error 'simple-type-error
           :format-control "delimiter should be a character or a string."))
  (string-downcase
    (replace-all string (if (stringp delimiter)
                            delimiter
                            (string delimiter))
                        "-")))

(defun title-case (string &key (remove-hyphens t))
  "Returns a string with the first letter of every word
  upcased, and the other ones downcased."
  (check-type string string)
  (let* ((clean (if remove-hyphens (replace-all string "-" " ") string))
         (words (remove-if #'(lambda (w) (zerop (length w)))
                           (split (string-trim *blank-chars* clean) #\space))))
    (with-output-to-string (stream)
      (when words
        (write-char (char-upcase (char (first words) 0)) stream)
        (write-string (string-downcase (subseq (first words) 1)) stream)
        (loop for word in (rest words) do
          (write-char #\space stream)
          (write-char (char-upcase (char word 0)) stream)
          (write-string (string-downcase (subseq word 1)) stream))))))

(defun make-template-parser (start-delimiter end-delimiter &key (ignore-case nil))
  "Returns a closure that can substitute variables
  delimited by \"start-delimiter\" and \"end-delimiter\"
  in a string, by the provided values."
  (check-type start-delimiter string)
  (check-type end-delimiter string)
  (when (or (string= start-delimiter "")
            (string= end-delimiter ""))
    (error 'simple-type-error
           :format-control "The empty string is not a valid delimiter."))
  (let ((start-len (length start-delimiter))
        (end-len (length end-delimiter))
        (test (if ignore-case
                  #'string-equal
                  #'string=)))

    (lambda (string values)
      (check-type string string)
      (unless (listp values)
        (error 'simple-type-error
               :format-control "values should be an association list."))

      (with-output-to-string (stream)
        (loop for prev = 0 then (+ j end-len)
              for i = (search start-delimiter string :start2 prev)
              for j = (when i (search end-delimiter string :start2 (+ i start-len)))
              while (and i j)
          do (write-string string stream :start prev :end i)
             (let ((entry (assoc (subseq string (+ i start-len) j)
                                 values
                                 :test test)))
               (if entry
                   (when (cdr entry)
                     (princ (cdr entry) stream))
                   (write-string string stream :start i :end (+ j end-len))))
          finally (write-string string stream :start prev))))))
