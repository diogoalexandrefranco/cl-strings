;;; -*- mode: lisp; encoding: (utf-8) -*-

(defpackage :cl-strings-tests
  (:use :common-lisp :cl-strings)
  (:export #:run-tests))

(in-package :cl-strings-tests)

(defvar *passed* 0)
(defvar *failed* 0)
(defvar *current-subtest* "")

(defun ok (expr &optional description)
  (if expr
      (incf *passed*)
      (progn
        (incf *failed*)
        (format t "  FAIL [~A] ~A~%" *current-subtest* description))))

(defun is (got expected &optional description)
  (if (equal got expected)
      (incf *passed*)
      (progn
        (incf *failed*)
        (format t "  FAIL [~A] ~A: got ~S, expected ~S~%"
                *current-subtest* description got expected))))

(defun run-tests ()
  (let ((*passed* 0)
        (*failed* 0)
        (*current-subtest* ""))
    (macrolet ((subtest (name &body body)
                 (let ((before-passed (gensym))
                       (before-failed (gensym)))
                   `(let ((*current-subtest* ,name)
                          (,before-passed *passed*)
                          (,before-failed *failed*))
                      ,@body
                      (let ((sub-passed (- *passed* ,before-passed))
                            (sub-failed (- *failed* ,before-failed)))
                        (format t "~A ~A (~D/~D)~%"
                                (if (zerop sub-failed) "PASS" "FAIL")
                                ,name
                                sub-passed
                                (+ sub-passed sub-failed))))))
               (is-error (form condition-type &optional description)
                 `(handler-case
                      (progn
                        ,form
                        (incf *failed*)
                        (format t "  FAIL [~A] ~A: expected ~S, got no condition~%"
                                *current-subtest* ,description ,condition-type))
                    (condition (c)
                      (if (typep c ,condition-type)
                          (incf *passed*)
                          (progn
                            (incf *failed*)
                            (format t "  FAIL [~A] ~A: got ~S, expected ~S~%"
                                    *current-subtest* ,description (type-of c) ,condition-type)))))))

    (subtest "ends-with"
      (ok (ends-with "1" "1" :ignore-case t) "equal strings")
      (ok (not (ends-with "1" "12" :ignore-case t)) "suffix lengthier than string")
      (ok (not (ends-with "123" "12" :ignore-case t)) "different strings")
      (ok (ends-with "123" "123" :ignore-case nil) "equal strings")
      (ok (ends-with "123A" "123a" :ignore-case t) "equal strings ignoring case")
      (ok (not (ends-with "123A" "123a" :ignore-case nil))
        "different strings not ignoring case")
      (ok (ends-with "123A" "123A" :ignore-case nil) "equal strings")
      (ok (not (ends-with "123A" "123a")) "default to not ignore case")
      (ok (ends-with "abcd" "") "empty suffix")
      (ok (not (ends-with "" "abcd")) "empty string")
      (ok (ends-with "" "") "both empty")
      (ok (not (ends-with "" nil)) "nil suffix")
      (ok (not (ends-with nil "")) "nil string")
      (ok (not (ends-with "NIL" nil)) "string NIL with nil suffix")
      (ok (not (ends-with nil "NIL")) "nil string with NIL suffix")
      (is-error (ends-with 3 3) 'type-error "Not strings")
      (is-error (ends-with 3 nil) 'type-error "Non-string with nil suffix"))

    (subtest "starts-with"
      (ok (starts-with "1" "1" :ignore-case t) "equal strings")
      (ok (not (starts-with "1" "12" :ignore-case t))
        "prefix lengthier than string")
      (ok (starts-with "123" "12" :ignore-case t) "does start with prefix")
      (ok (starts-with "123" "123" :ignore-case nil) "equal strings")
      (ok (starts-with "a123A" "A123" :ignore-case t)
        "starts with if ignoring case")
      (ok (not (starts-with "123A" "123a" :ignore-case nil))
        "doesn't start with if not ignoring case")
      (ok (starts-with "123A" "123A" :ignore-case nil) "equal strings")
      (ok (not (starts-with "123A" "123a")) "default to not ignore case")
      (ok (starts-with "abcd" "") "empty prefix")
      (ok (not (starts-with "" "abcd")) "empty string")
      (ok (starts-with "" "") "both empty")
      (ok (not (starts-with "" nil)) "nil prefix")
      (ok (not (starts-with nil "")) "nil string")
      (ok (not (starts-with "NIL" nil)) "string NIL with nil prefix")
      (ok (not (starts-with nil "NIL")) "nil string with NIL prefix")
      (is-error (starts-with 3 3) 'type-error "Not strings")
      (is-error (starts-with 3 nil) 'type-error "Non-string with nil prefix"))

    (subtest "shorten"
      (is (shorten "123456789" 5) "12345..." "shorten with default")
      (is (shorten "123456789" 8) "12345678..." "shorten close to the end")
      (is (shorten "123456789" 9) "123456789" "same length")
      (is (shorten "123456789" 15) "123456789" "smaller length")
      (is (shorten "123456789" 0) "..." "0 length")
      (is (shorten "123456789" 5 :truncate-string ", etc.") "12345, etc."
        "different truncate-string")
      (is (shorten "123456789" 5 :truncate-string nil) "12345"
        "truncate-string nil")
      (is (shorten "123456789" 5 :truncate-string "") "12345"
        "truncate-string empty")
      (is (shorten "123456789" 0 :truncate-string "") ""
        "truncate-string empty and no length")
      (is-error (shorten "123456789" -1) 'type-error "negative length")
      (is (shorten nil 5) nil "nil string"))

    (subtest "repeat"
      (is (repeat "123" 2) "123123" "normal correct case")
      (is (repeat "123" 2 :separator "") "123123" "using :separator")
      (is (repeat "12345" 4 :separator ", ") "12345, 12345, 12345, 12345"
        "with custom :separator")
      (is (repeat "123456789" 0) "" "0 repeats")
      (is-error (repeat "123456789" nil) 'type-error "nil repeats")
      (is (repeat "" 10) "" "empty string")
      (is (repeat "" 5 :separator ".") "...." "empty string with separator"))

    (subtest "join"
      (is (join (list "ab" "cd" "ef")) "abcdef" "normal case")
      (is (join (list "ab" "cd" "ef") :separator "") "abcdef"
        "normal case with delimiter")
      (is-error (join (list "ab" "cd" "ef") :separator nil) 'type-error
        "nil separator")
      (is (join (list "ab") :separator ", ") "ab" "just one element")
      (is (join nil :separator ", ") "" "null list")
      (is (join (list "ab" "cd" "ef") :separator ", ") "ab, cd, ef"
        "normal case with delimiter"))

    (subtest "replace-all"
      (is (replace-all "the man bit the dog" "man" "snake")
            "the snake bit the dog" "simple replace")
      (is (replace-all "the man bit the dog" "MAN" "snake")
            "the man bit the dog" "does not ignore case by default")
      (is (replace-all "the man bit the dog" "MAN" "snake" :ignore-case t)
            "the snake bit the dog" "simple replace")
      (is (replace-all "the man bit the other man" "Man" "snake" :ignore-case t)
            "the snake bit the other snake" "multiple replaces")
      (is (replace-all "the man bit the dog" "the " "")
            "man bit dog" "replace for nothing")
      (is (replace-all "the man bit the dog" "" "snake")
            "the man bit the dog" "no replace")
      (is (replace-all "the man bit the other man" "man" "snake" :count 1)
            "the snake bit the other man" "replace first occurrence only")
      (is (replace-all "the man bit the other man" "MAN" "snake" :ignore-case t :count 1)
            "the snake bit the other man" "replace first ignoring case")
      (is (replace-all "a a a" "a" "b" :count 2)
            "b b a" "replace first two occurrences")
      (is (replace-all "a a" "a" "b" :count 5)
            "b b" "count larger than matches")
      (is (replace-all "a a" "a" "b" :count 0)
            "a a" "count zero makes no replacements")
      (is (replace-all "a a" "a" "b" :count -1)
            "a a" "negative count makes no replacements")
      (is (replace-all "a a" "a" "b" :count nil)
            "b b" "nil count replaces all")
      (is-error (replace-all "a a" "a" "b" :count "1") 'type-error
            "non-integer count"))

    (subtest "chars"
      (is (chars "foo bar") (list #\f #\o #\o #\SPACE #\b #\a #\r) "standard chars")
      (is (chars "") nil "empty string")
      (is-error (chars 32) 'type-error "Test type error"))

    (subtest "split"
      (is (split "crazy foo bar") (list "crazy" "foo" "bar")
        "simple split")
      (is (split "crazy  foo bar") (list "crazy" "" "foo" "bar")
        "simple split with empty string")
      (is (split "crazy foo bar" #\space) (list "crazy" "foo" "bar")
        "split by space character")
      (is (split "crazy foo bar" " ") (list "crazy" "foo" "bar")
        "split by space string")
      (is (split "crazy foo bar" #\f) (list "crazy " "oo bar")
        "split by character f")
      (is (split "crazy foo bar" " foo") (list "crazy" " bar")
        "split by string \" foo\"")
      (is (split "crazy foo bar" " Foo") (list "crazy foo bar")
        "split by string \" Foo\"")
      (is (split "crazy foo bar" " Foo" :ignore-case t) (list "crazy" " bar")
        "split by string \" Foo\"")
      (is (split "crazy foo bar" :ignore-case t) (list "crazy" "foo" "bar")
        "split with keyword argument and default separator")
      (is (split "crazy bar" "")
        (list #\c #\r #\a #\z #\y #\space #\b #\a #\r) "split by the empty string")
      (is (split "" "foo") (list "") "empty string")
      (is (split "" "") nil "both-empty")
      (is-error (split 34 "foo") 'type-error "Test type error")
      (is-error (split "crazy bar" '||) 'type-error "Symbol separator")
      (is-error (split "crazy bar" 123) 'type-error "Numeric separator"))

    (subtest "chop"
      (is (chop "the man bit the dog" 4) (list "the " "man " "bit " "the " "dog")
        "Simple chop")
      (is (chop "the man bit the dog" 12) (list "the man bit " "the dog")
        "Big chop")
      (is (chop "the man bit the dog" 19) (list "the man bit the dog")
        "Chop with full length")
      (is (chop "the man bit the dog" 30) (list "the man bit the dog")
        "Bigger chop than string")
      (is (chop "foo bar" 1) (list "f" "o" "o" " " "b" "a" "r")
        "Chop by one")
      (is (chop "foo bar" 0) (list "foo bar")
        "Chop by zero")
      (is (chop "foo bar" -8) (list "foo bar")
        "Chop by negative number")
      (is-error (chop 34 3) 'type-error "Test type error"))

    (subtest "toggle-case"
      (is (toggle-case "This Stuff Is Crazy") "tHIS sTUFF iS cRAZY"
        "Simple case")
      (is (toggle-case "mY aUNT hAS 3 dOGS!") "My Aunt Has 3 Dogs!"
        "With neutral characters")
      (is (toggle-case "") ""
        "Empty string")
      (is-error (toggle-case 34) 'type-error
        "Not a string"))

    (subtest "format-number"
      (is (format-number 34) "34" "Simplest case")
      (is (format-number 39.2) "39" "Round down")
      (is (format-number 39.6) "40" "Round up")
      (is (format-number 0.5) "1" "Round half up")
      (is (format-number 2.5) "3" "Round half up, not to even")
      (is (format-number -2.5) "-3" "Round half away from zero when negative")
      (is (format-number 0.125 :precision 2) "0.13" "Round half up with precision")
      (is (format-number 9.999 :precision 2) "10.00" "Rounding carries into integer part")
      (is (format-number -10.3) "-10" "Negative number")
      (is (format-number -0.5 :precision 2) "-0.50" "Negative number between -1 and 0")
      (is (format-number -0.05 :precision 2) "-0.05" "Negative small fraction")
      (is (format-number -0.001 :precision 2) "0.00" "Negative number rounding to zero")
      (is (format-number -0.4) "0" "Negative fraction rounding to 0")
      (is (format-number -0.6) "-1" "Negative fraction rounding to -1")
      (is (format-number 3.419 :precision 1) "3.4" "Precision 1")
      (is (format-number 3.419 :precision 2) "3.42" "Precision 2")
      (is (format-number 3.419 :precision 3) "3.419" "Precision 3")
      (is (format-number 3.419 :precision 4) "3.4190" "Precision 4")
      (is (format-number 3.419 :precision 5) "3.41900" "Precision 5")
      (is (format-number -3.419 :precision 5) "-3.41900" "Precision 5, negative")
      (is (format-number -3.419 :precision 5 :decimal-separator "!") "-3!41900"
        "Custom decimal separator")
      (is (format-number 3419.26 :precision 2) "3,419.26" "Default delimiters")
      (is (format-number 3419.26 :precision 1 :order-separator #\.) "3.419.3"
        "Custom order separator as char")
      (is (format-number 3419.26 :precision 1 :order-separator ".") "3.419.3"
        "Custom order separator as string")
      (is (format-number 212322.4473d0 :precision 4 :order-separator ",")
        "212,322.4473" "Right precision with big decimal number")
      (is (format-number 123456789) "123,456,789" "Exact large integer")
      (is (format-number 1234567890123456789) "1,234,567,890,123,456,789"
        "Exact bignum integer")
      (is (format-number 1.5e-7 :precision 8) "0.00000015" "Small float in exponent notation")
      (is (format-number 2.5e8) "250,000,000" "Large single float in exponent notation")
      (is (format-number 1d22) "10,000,000,000,000,000,000,000" "Large double float")
      (is (format-number -0.0 :precision 1) "0.0" "Negative zero")
      (is (let ((*print-base* 16))
            (format-number 22321.4 :precision 2))
        "22,321.40" "Independent of *print-base*")
      (is (format-number 1/3 :precision 4) "0.3333" "Positive ratio")
      (is (format-number -1/3 :precision 4) "-0.3333" "Negative ratio")
      (is (format-number 22321.4 :precision 4 :order-separator "")
        "22321.4000" "Empty order separator")
      (is (format-number 22321.4 :precision 4 :order-separator nil)
        "22321.4000" "Null order separator")
      (is-error (format-number "3419") 'type-error "Number must be a number")
      (is-error (format-number #C(1 2)) 'type-error "Complex number not allowed")
      (is-error (format-number 3419.25 :precision -3) 'type-error
        "Precision must be 0 or higher")
      (is-error (format-number 3419.25 :precision 1.5) 'type-error
        "Precision must be an integer")
      (is-error (format-number 3419.25 :precision 3 :order-separator 4)
        'type-error "Separators must be a char or a string"))

    (subtest "parse-number"
      (ok (= (parse-number "0") 0) "Zero")
      (ok (= (parse-number "-5") -5) "Negative")
      (ok (= (parse-number "3.1") 3.1) "Decimal")
      (ok (= (parse-number "-10.9") -10.9) "Negative and decimal")
      (ok (= (parse-number "-10,9" :decimal-separator #\,) -10.9)
        "Custom char separator")
      (ok (= (parse-number "+2332") 2332) "Positive sign in front")
      (ok (= (parse-number "-13,92" :decimal-separator ",") -13.92)
        "Custom string separator")
      (ok (= (parse-number "1 234 456" :order-separator " ") 1234456)
        "With order separator")
      (ok (= (parse-number "123" :order-separator "") 123)
        "Empty string order separator")
      (ok (= (parse-number "1,234,456.9" :order-separator #\,) 1234456.9)
        "Order separator and decimal")
      (ok (= (parse-number "-1,234-22" :decimal-separator "-" :order-separator ",")
                   -1234.22) "Order separator, custom decimal separator and negative")
      (ok (= (parse-number "2e0") 2) "Scientific notation")
      (ok (= (parse-number "1E3") 1000) "Scientific notation uppercase E")
      (ok (= (parse-number "1e+3") 1000) "Scientific notation explicit plus")
      (ok (= (parse-number "1E+3") 1000) "Scientific notation uppercase E and plus")
      (ok (= (parse-number "-2.3e2") -230)
        "Scientific notation, decimal and negative")
      (ok (= (parse-number "-2.3E2") -230)
        "Scientific notation uppercase E, decimal and negative")
      (ok (= (parse-number "-20.1e-1") -2.01)
        "Scientific notation with negative exponent")
      (ok (= (parse-number "-2,3e2" :decimal-separator ",") -230)
        "Scientific notation with custom decimal separator")
      (ok (= (parse-number "10/2") 5) "Fractional number")
      (ok (= (parse-number "-10/3") -10/3) "Fractional negative number")
      (ok (= (parse-number "-.3") -0.3) "No integer part in decimal number")
      (ok (= (parse-number "-3.") -3) "No decimal part in decimal number")
      (is-error (parse-number "") 'parse-error "Empty string")
      (is-error (parse-number "-") 'parse-error "Lone minus")
      (is-error (parse-number "+") 'parse-error "Lone plus")
      (is-error (parse-number ".") 'parse-error "Lone decimal separator")
      (is-error (parse-number "1e-") 'parse-error "Missing exponent digits after minus")
      (is-error (parse-number "1e+") 'parse-error "Missing exponent digits after plus")
      (is-error (parse-number "1/") 'parse-error "Missing denominator")
      (is-error (parse-number "/2") 'parse-error "Missing numerator")
      (is-error (parse-number "/") 'parse-error "Lone slash")
      (is-error (parse-number "2ea") 'parse-error "Not a number")
      (is-error (parse-number "2e3.4") 'parse-error
        "Decimal exponent not allowed")
      (is-error (parse-number "10/3.4") 'parse-error
        "Decimal denominator not allowed")
      (is-error (parse-number "3 123,123" :order-separator " ") 'parse-error
        "Two different order separators not allowed")
      (is-error (parse-number "123" :decimal-separator "") 'type-error
        "Empty decimal separator not allowed"))

    (subtest "clean-diacritics"
      (is (clean-diacritics "") "" "Empty string")
      (is (clean-diacritics "no diacritics") "no diacritics" "No diacritics")
      (is (clean-diacritics "Déjà vu") "Deja vu" "Clean multiple diacritics")
      (is (clean-diacritics "ÀÀÀÀÀÀÀhhh") "AAAAAAAhhh" "Upcase diacritics")
      (is (clean-diacritics "ðÐ") "dD" "Icelandic eth")
      (is-error (clean-diacritics 3) 'type-error "Not a string")
      (is (clean-diacritics nil) "" "Null argument"))

    (subtest "clean"
      (is (clean "") "" "Empty string")
      (is (clean "no double spaces") "no double spaces" "No double spaces")
      (is (clean " foo bar") "foo bar" "Left trim")
      (is (clean " foo bar ") "foo bar" "Left and right trim")
      (is (clean " foo  bar ") "foo bar" "Left and right trim")
      (is (clean "   the   man  bit  the    dog   ") "the man bit the dog"
        "Multiple spaces everywhere")
      (is (clean "zzzthezzzzmanzzzzzbitzzzzzthezzzzzzdogz" :char #\z)
        "thezmanzbitzthezdog" "Multiple spaces everywhere")
      (is-error (clean 3) 'type-error "Not a string")
      (is-error (clean nil) 'type-error "Null argument"))

    (subtest "trim"
      (is (trim "") "" "Empty string")
      (is (trim "foo bar") "foo bar" "No whitespace")
      (is (trim "  foo bar  ") "foo bar" "Spaces on both sides")
      (is (trim (format nil " ~C~%foo bar~C~C " #\Tab #\Return #\Newline))
        "foo bar" "Mixed blank characters")
      (is (trim "   ") "" "Only whitespace")
      (is (trim "xxfoo barxx" :char-bag #\x) "foo bar" "Custom char")
      (is (trim "xyfoo baryx" :char-bag "xy") "foo bar" "Custom string char-bag")
      (is (trim "xyfoo baryx" :char-bag '(#\x #\y)) "foo bar" "Custom list char-bag")
      (is (trim "  foo  " :char-bag nil) "  foo  " "Nil char-bag trims nothing")
      (is-error (trim 3) 'type-error "Not a string")
      (is-error (trim nil) 'type-error "Null argument")
      (is-error (trim "foo" :char-bag 3) 'type-error "Invalid char-bag"))

    (subtest "trim-left"
      (is (trim-left "") "" "Empty string")
      (is (trim-left "  foo bar  ") "foo bar  " "Trims left spaces only")
      (is (trim-left (format nil "~C~%foo bar " #\Tab)) "foo bar " "Trims left blank chars")
      (is (trim-left "xxfoo barxx" :char-bag #\x) "foo barxx" "Custom char")
      (is (trim-left "xyfoo baryx" :char-bag "xy") "foo baryx" "Custom string char-bag")
      (is-error (trim-left 3) 'type-error "Not a string")
      (is-error (trim-left "foo" :char-bag 3) 'type-error "Invalid char-bag"))

    (subtest "trim-right"
      (is (trim-right "") "" "Empty string")
      (is (trim-right "  foo bar  ") "  foo bar" "Trims right spaces only")
      (is (trim-right (format nil " foo bar~C~%" #\Tab)) " foo bar" "Trims right blank chars")
      (is (trim-right "xxfoo barxx" :char-bag #\x) "xxfoo bar" "Custom char")
      (is (trim-right "xyfoo baryx" :char-bag "xy") "xyfoo bar" "Custom string char-bag")
      (is-error (trim-right 3) 'type-error "Not a string")
      (is-error (trim-right "foo" :char-bag 3) 'type-error "Invalid char-bag"))

    (subtest "insert"
      (is (insert "man " "the bit the dog" :position 4) "the man bit the dog"
        "Simple case")
      (is (insert "the " "man bit the dog" :position 0) "the man bit the dog"
        "Insert at the start")
      (is (insert "dog" "the man bit the ") "the man bit the dog"
        "Insert at the end by default")
      (is (insert "dog" "the man bit the " :position nil) "the man bit the dog"
        "Insert at the end with explicit nil position")
      (is (insert "" "foo" :position 1) "foo" "Insert empty string")
      (is (insert "foo" "" :position 0) "foo" "Insert into empty string")
      (is (insert "foo" "") "foo" "Into empty string with default pos")
      (is-error (insert "foo" 3 :position 0) 'type-error "Original not a string")
      (is-error (insert " bar" "foo" :position 10) 'type-error "Out of bounds")
      (is-error (insert " bar" "foo" :position -1) 'type-error "Negative position")
      (is-error (insert "a" "bc" :position 1.5) 'type-error "Non-integer position")
      (is-error (insert nil "foo" :position 0) 'type-error "Insert nil"))

    (subtest "camel-case"
      (is (camel-case "the man bit the dog") "theManBitTheDog" "Simple case")
      (is (camel-case "") "" "Empty string")
      (is (camel-case "   ") "" "Whitespace-only string")
      (is (camel-case "the") "the" "Only one word lowercase")
      (is (camel-case "the ") "the" "Only one word and space")
      (is (camel-case " the") "the" "One space followed by a word")
      (is (camel-case "foo  bar") "fooBar" "Consecutive spaces")
      (is (camel-case "-foo-bar" :delimiter "-") "fooBar" "Leading custom delimiter")
      (is (camel-case "The man bit the dog") "TheManBitTheDog"
        "Already an uppercase letter")
      (is (camel-case "893") "893" "String starting with numericals char")
      (is (camel-case "The man bit the dog" :delimiter "e ") "ThMan bit thDog"
        "With a specified delimiter")
      (is-error (camel-case 893) 'type-error "Not a string")
      (is-error (camel-case "11" :delimiter 21) 'simple-type-error "Not a string"))

    (subtest "snake-case"
      (is (snake-case "the man bit the dog") "the_man_bit_the_dog" "Simple case")
      (is (snake-case "") "" "Empty string")
      (is (snake-case "   ") "" "Whitespace-only string")
      (is (snake-case "the") "the" "Only one word")
      (is (snake-case " the") "the" "Leading white space")
      (is (snake-case "the ") "the" "Trailing white space")
      (is (snake-case "foo  bar") "foo_bar" "Consecutive spaces")
      (is (snake-case "-foo-bar" :delimiter "-") "foo_bar" "Leading custom delimiter")
      (is (snake-case "The man bit The dog" :delimiter "e ") "Th_man bit th_dog"
        "Replacing more than one char")
      (is-error (snake-case 893) 'type-error "First arg not a string")
      (is-error (snake-case "The man bit the dog" :delimiter 21) 'type-error
        "Second arg not a string"))

    (subtest "kebab-case"
      (is (kebab-case "the man bit the dog") "the-man-bit-the-dog" "Simple case")
      (is (kebab-case "") "" "Empty string")
      (is (kebab-case "The man bit the dog" :delimiter "e ") "th-man bit th-dog"
        "Replacing more than one char")
      (is (kebab-case "THE man BIT the DOG") "the-man-bit-the-dog"
        "Uppercase in the string")
      (is-error (kebab-case 893) 'type-error "First arg not a string")
      (is-error (kebab-case "The man bit the dog" :delimiter 21) 'type-error
        "Second arg not a string"))

    (subtest "title-case"
      (is (title-case "the man bit the dog") "The Man Bit The Dog" "Simple case")
      (is (title-case "") "" "Empty string")
      (is (title-case "---") "" "Only hyphens")
      (is (title-case "foo  bar") "Foo Bar" "Consecutive spaces")
      (is (title-case "foo - bar") "Foo Bar" "Spaces around hyphen")
      (is (title-case "The man-bit-the dog" :remove-hyphens nil)
        "The Man-bit-the Dog" "Keeping hyphens")
      (is (title-case "THE-man-BIT the-DOG") "The Man Bit The Dog"
        "Uppercase in the string and removing hyphens")
      (is-error (title-case 893) 'type-error "First arg not a string"))

    (subtest "make-template-parser"
      (is (funcall (make-template-parser "{{" "}}")
                   "Hello {{name}}, welcome to {{website}}!"
                   '(("name" . "Sam") ("website" . "cl-strings")))
          "Hello Sam, welcome to cl-strings!"
          "Normal case")
      (is (funcall (make-template-parser "%" "%")
                   "Hello %name%!"
                   '(("name" . "Sam")))
          "Hello Sam!"
          "Identical start and end delimiters")
      (is (funcall (make-template-parser "{" "}{")
                   "a{x}{y}{"
                   '(("x" . "1") ("y" . "2")))
          "a1y}{"
          "Overlapping start and end delimiters")
      (is (funcall (make-template-parser "{{" "}}")
                   "Hello {{name}}!"
                   '(("name" . nil)))
          "Hello !"
          "Known variable with nil value")
      (is (funcall (make-template-parser "<" ">")
                   "<Hello> <name>, welcome to <website><>!"
                   '(("name" . "Sam") ("website" . "cl-strings")))
          "<Hello> Sam, welcome to cl-strings<>!"
          "With unknown variables")
      (is (funcall (make-template-parser "<" ">")
                   "<Hello> <name>, welcome to <website><>!"
                   '(("name" . "Sam") ("Website" . "cl-strings")))
          "<Hello> Sam, welcome to <website><>!"
          "Different case on a variable name")
      (is (funcall (make-template-parser "<" ">" :ignore-case t)
                   "<Hello> <name>, welcome to <website><>!"
                   '(("name" . "Sam") ("Website" . "cl-strings")))
          "<Hello> Sam, welcome to cl-strings<>!"
          "Ignore case -> true")
      (is (funcall (make-template-parser "<" ">" :ignore-case t)
                   "<Hello> <na<me>, welcome to <website><>!"
                   '(("na<me" . "Sam") ("Website" . "cl-strings")))
          "<Hello> Sam, welcome to cl-strings<>!"
          "With open separator in the middle")
      (is (funcall (make-template-parser "<" ">" :ignore-case t)
                   "<Hello> <na>me>, welcome to <website><>!"
                   '(("na" . "Sam") ("Website" . "cl-strings")))
          "<Hello> Samme>, welcome to cl-strings<>!"
          "With two close separators")
      (is (funcall (make-template-parser "$${{" "}}")
                   "$${{Hello}} $${{name}}, welcome to $${{website}}}}!"
                   '(("name" . "Sam") ("website" . "cl-strings")))
          "$${{Hello}} Sam, welcome to cl-strings}}!"
          "With different lengths and extra close tag")
      (is-error (funcall (make-template-parser "" "")
                   "$${{Hello}} $${{name}}, welcome to $${{website}}}}!"
                   '(("name" . "Sam") ("website" . "cl-strings")))
          'type-error "Empty strings in template delimiters")
      (is-error (funcall (make-template-parser 3 4)
                   "$${{Hello}} $${{name}}, welcome to $${{website}}}}!"
                   '(("name" . "Sam") ("website" . "cl-strings")))
          'type-error "Bad types in template delimiters")
      (is (funcall (make-template-parser "{{" "}}")
                   ""
                   '(("name" . "Sam") ("website" . "cl-strings")))
          "" "Empty string")
      (is-error (funcall (make-template-parser "{{" "}}")
                   45 '(("name" . "Sam") ("website" . "cl-strings")))
          'type-error "Bad type on string"))

    (format t "~%Total: ~D passed, ~D failed~%" *passed* *failed*)
    (zerop *failed*))))
