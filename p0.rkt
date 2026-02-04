#lang racket

;; Project 0 Tic-tac-toe with Racket
;; 
;; Please immediately read README.md

(provide board?
         next-player
          valid-move?
          make-move
          winner?
          calculate-next-move)

;; 
;; Useful utility functions
;;

;; Returns the number of elements in l for which the predicate f
;; evaluates to #t. For example:
;;
;;    (count (lambda (x) (> x 0)) '(-5 0 1 -3 3 4)) => 3
;;    (count (lambda (x) (= x 0)) '(-5 0 1 -3 3 4)) => 1
;; 
;; This function is useful for later parts, especially winner?, where
;; you can use it to count if the length of the row is equal to the
;; number of elements in the row containing 'X (or 'O).
(define (count f l)
  (cond [(empty? l) 0]
        [(f (car l)) (add1 (count f (cdr l)))]
        [else (count f (cdr l))]))

;; 
;; Your solution begins here
;;

;; Check whether a list is a valid board
(define (symbols? lst)
  (cond [(empty? lst) #t]
        [(or (equal? (first lst) 'X)
             (equal? (first lst) 'O)
             (equal? (first lst) 'E))
         (symbols? (rest lst))]
        [else #f]))

(define (board? lst)
  (define xcount (count (λ (x) (equal? x 'X)) lst))
  (define ocount (count (λ (x) (equal? x 'O)) lst))
  
  (and (integer? (sqrt (length lst)))
       (symbols? lst)
       (<= (abs (- xcount ocount)) 1)
       (>= xcount ocount)))

;; From the board, calculate who is making a move this turn
(define (next-player board)
  (define xcount (count (λ (x) (equal? x 'X)) board))
  (define ocount (count (λ (x) (equal? x 'O)) board))
  (if (= xcount ocount) 'X 'O))

;; If player ('X or 'O) want to make a move, check whether it's this
;; player's turn and the position on the board is empty ('E)
(define (valid-move? board row col player)
  (define N (sqrt (length board)))
  (define index (+ col (* row N)))
  (and (list? board)
       (number? row)
       (number? col)
       (or (equal? player 'X) (equal? player 'O))
       (equal? player (next-player board))
       (equal? (list-ref board index) 'E)))

;; To make a move, replace the position at (row,col) to the player's
;; (either 'X or 'O).
;; 
;; Hint: the board is a one-dimensional list. Figure out a formula for
;; (row,col) in terms of the board and use list-set.
(define (make-move board row col player)
  (define (take l n)
    (if (equal? n 0) '()
        (cons (first l) (take (rest l) (- n 1)))))
  (define (drop l n)
    (cond [(or (zero? n) (null? l)) l]
          [else (drop (cdr l) (- n 1))]))
  (define N (sqrt (length board)))
  (define index (+ col (* row N)))
  (append (take board index) (list player) (drop board (+ index 1))))

;; Determine whether or not there is a winner
;; 
;; Hint: write a function to grab all rows, all columns, and the
;; diagonals. Then check if any of them (consider using `ormap`) has
;; the property that the count of cells with 'X (or 'O) is equal to
;; its length.
(define (rows board)
  (define N (sqrt (length board)))
  (define (take l n)
    (if (equal? n 0) '()
        (cons (first l) (take (rest l) (- n 1)))))
  (define (drop l n)
    (cond [(or (zero? n) (null? l)) l]
          [else (drop (cdr l) (- n 1))]))
  (define (h lst)
    (if (empty? lst) '()
        (cons (take lst N) (h (drop lst N)))))
  (h board))

(define (get-cell board r c)
  (list-ref board (+ c (* r (sqrt (length board))))))

(define (col board c)
  (define N (sqrt (length board)))
  (define (fcol r)
    (if (= r N) '()
        (cons (get-cell board r c) (fcol (+ r 1)))))
    (fcol 0))

(define (columns board)
  (define N (sqrt (length board)))
  (define (acols c)
    (if (= c N) '()
        (cons (col board c) (acols (+ c 1)))))
  (acols 0))

(define (diaglr board)
  (define N (sqrt (length board)))
  (define (dia i)
    (if (= i N) '()
        (cons (get-cell board i i) (dia (+ i 1)))))
  (dia 0))

(define (diagrl board)
  (define N (sqrt (length board)))
  (define (dia i)
    (if (= i N) '()
        (cons (get-cell board i (- N 1 i)) (dia (+ i 1)))))
  (dia 0))

(define (diagonals board)
  (list (diaglr board)
        (diagrl board)))

(define (list-winner? l player)
  (andmap (λ (x) (equal? x player)) l))

(define (winner? board)
  (define lists (append (rows board)
                        (columns board)
                        (diagonals board)))
  (cond [(ormap (λ (l) (list-winner? l 'X)) lists) 'X]
        [(ormap (λ (l) (list-winner? l 'O)) lists) 'O]
        [else #f]))

;;
;; BONUS part! Do not do *attempt* this part until you have 100% on
;; the autograder! (Reach out to kkmicins@syr.edu to grade)
;; 

;; The board is the list containing E O X
;; Player will always be 'O
;; returns a pair of x and y
(define (calculate-next-move board player)
  'todo)

