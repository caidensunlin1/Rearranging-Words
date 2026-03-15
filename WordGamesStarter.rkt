;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname WordGamesStarter) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/batch-io)
(define LOCATION "C:\\Users\\CS Student\\Desktop\\csci245\\introRacket\\otherStuff\\words.txt")
(define DICT (read-lines LOCATION))
 
;(define (alternative-words s)
  ;(in-dictionary
   ; (words->strings (arrangements (string->word s)))))
 
; List-of-words -> List-of-strings
; turns all Words in low into Strings 
(define (words->strings low)
  (cond
    [(empty? low)
     '()]
    [else
     (cons (word->string (first low))
           (words->strings (rest low)))]))
(check-expect (words->strings
               (list (list "h" "e" "l" "l" "o") (list "w" "o" "r" "l" "d"))) (list "hello" "world")) 

 
; List-of-strings -> List-of-strings
; picks out all those Strings that occur in the dictionary
; look at section 12.1 to load the dictionary AS-LIST
(define (in-dictionary los)
  (cond
    [(empty? los)
     '()]
    [(member? (first los) DICT)
     (cons (first los) (in-dictionary (rest los)))]
    [else
     (in-dictionary (rest los))]))
(define list-of-words (list "Aaronic" "abaciscus" "caky" "??notAWord??" "1"))
(check-expect  (in-dictionary list-of-words) (list "Aaronic" "abaciscus" "caky"))

; EXERCISE 209
; String -> Word
; converts s to the chosen word representation 
(define (string->word s)
  (explode s))
(check-expect (string->word "hello") (list "h" "e" "l" "l" "o"))

; Word -> String
; converts w to a string
(define (word->string w)
  (implode w))
(check-expect (word->string (list "h" "e" "l" "l" "o")) "hello")



; SECTION 12.4 code

; A Word is one of:
; – '() or
; – (cons 1String Word)
; interpretation a Word is a list of 1Strings (letters)

; Word as a list-of-letters -> List-of-words
; finds all rearrangements of word
;(check-expect (arrangements '()) (list '()) )
;(check-expect (arrangements ("a")) (list (list "a")))
;(check-expect (arrangements ("a" "b")) (list (list "a" "b") (list "b" "a")))
;(define (arrangements w)
;  (cond
;    [(empty? w) (list '())]
;    [else (insert-everywhere/in-all-words (first w)
;            (arrangements (rest w)))]))

; add insert-everywhere/in-all-words to your wish list
; add insert-everywhere/in-one-word to your wish list (DrDJ's recommendation)
; need a 3rd function that takes a letter and a list-of-words and adds
; the letter to the front of each word

;insert-everywhere/in-all-words: input is a letter and list-of-words
;output: a list-of-words
(check-expect (insert-everywhere/in-all-words "a" '()) '())
(check-expect (insert-everywhere/in-all-words "a" (list (list "b") (list "c"))) (list (explode "ab") (explode "ba")
                                              (explode "ac") (explode "ca")))
(define (insert-everywhere/in-all-words letter low)
  (cond
    [(empty? low)
     '()]
    [else
     (append (insert-everywhere/in-one-word letter (first low)) (insert-everywhere/in-all-words letter (rest low)))]))
    

(check-expect (insert-everywhere/in-one-word "d" (list "e" "r"))
              (list (explode "der") (explode "edr") (explode "erd")))

(check-expect (insert-everywhere/in-one-word "a" (explode "bcd"))
              (list (explode "abcd") (explode "bacd") (explode "bcad") (explode "bcda")))
;add insert-everywhere/in-one-word input is a letter and a word
;output: list-of-words
(define (insert-everywhere/in-one-word letter word)
  (cond
	[(empty? word)
 	(list (list letter))] ; Base case
	[else
 	(append
  	(list (cons letter word)) ; Insert at the beginning
  	(insert-helper (first word)
                 	(insert-everywhere/in-one-word letter (rest word))))])) ; Recursive case

; insert-helper input is the first letter of word and the rest of word
; output 
(define (insert-helper first-word rest-word)
  (cond
	[(empty? rest-word) '()] ;word is empty. 
	[else
 	(cons (cons first-word (first rest-word))
       	(insert-helper first-word (rest rest-word)))])) ; Recur for the rest

(check-expect
 (insert-helper 'b '((a c d) (c a d) (c d a)))
 '((b a c d) (b c a d) (b c d a)))

;3 ways to make a list:
; 1) use the cons to prepend an element to a list
; 2) use list to create a list from zero or more elements
; 3) use "append" to create a list from the contents of two or more list

; Word -> List-of-words
; creates all rearrangements of the letters in w
(define (arrangements w)
  (cond
    [(empty? w) (list '())]
    [else (insert-everywhere/in-all-words (first w)
            (arrangements (rest w)))]))
(check-expect (arrangements (explode "hi")) (list (explode "hi") (explode "ih")))

; str -> list(str)
(define (alternative-words s)
  (in-dictionary
    (words->strings (arrangements (string->word s)))))
(check-expect (alternative-words "dear") (list "dear" "daer" "dare" "ared" "read"))
(check-expect (alternative-words "cat") (list "cat" "act"))

