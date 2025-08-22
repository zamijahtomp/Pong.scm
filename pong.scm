;; pong.scm
;; CSC-151-02 (Fall)
;; Mini-Project 8 : A Simple Pong Game
;; Drilon Qerimi, Zamijah Shakeur-Tompkins, Rihaan Bhansali, Yanellie Ireland
;; 2023-12-15
(import canvas)
(import html)
(import music)
; Canvas Dimensions
(define canv_w 760)
(define canv_h 760)
(define canv (make-canvas canv_w canv_h))
; Border dimensions
(define border_top 160)
(define border_right (- canv_w 45))
(define border_bottom (- canv_h 30))
(define border_left 45)
(define middle (+ (/ (- border_right border_left) 2) border_left))
; Paddle coordinates
(define paddle_h 100)
(define paddle_1_y (vector (+ (/ (- border_bottom border_top) 2) paddle_h)))
(define paddle_2_y (vector (+ (/ (- border_bottom border_top) 2) paddle_h)))
(define paddle_1_top 
  (lambda ()
    (vector-ref paddle_1_y 0)))
(define paddle_1_bottom 
  (lambda ()
    (+ (vector-ref paddle_1_y 0) 100)))
(define paddle_2_top 
  (lambda ()
    (vector-ref paddle_2_y 0)))
(define paddle_2_bottom 
  (lambda ()
    (+ (vector-ref paddle_2_y 0) 100)))
; Paddle movements
(define paddle_2_up
  (lambda () (vector-set! paddle_2_y 0 (- (vector-ref paddle_2_y 0) 10))))
(define paddle_2_down 
  (lambda () (vector-set! paddle_2_y 0 (+ (vector-ref paddle_2_y 0) 10))))
(define paddle_1_up
  (lambda () (vector-set! paddle_1_y 0 (- (vector-ref paddle_1_y 0) 10))))
(define paddle_1_down 
  (lambda () (vector-set! paddle_1_y 0 (+ (vector-ref paddle_1_y 0) 10))))
; Ball Coordinates
(define ball_r 20)
(define ball_x (vector middle))
(define ball_y (vector (- (- border_bottom border_top) 110)))
; Ball's speed
(define ball_dx (vector 2))
(define ball_dy (vector -2))
; Scores
(define p1_score (vector 0))
(define p2_score (vector 0))
; SFX
;;; (div d n) -> duration?
;;;   d : duration?
;;;   n : integer? a non-negative number
;;; Returns a new duration after dividing the given duration by the given integer
(define div
  (lambda (d n)
    (dur (numerator d) (*  (denominator d) n))))
;;; (blop lo hi d) -> compositon?
;;;   lo : integer? a non-negative number
;;;   hi : integer? a non-negative number
;;;   d : duration?
;;; Produces a blop sound effect
(define blop
  (lambda (lo hi d)
    (seq (note-freq lo (div d 5)) (note-freq hi (div d 5))
         (note-freq (/ (+ lo hi) 2) (div d 3)))))
; Key press detection
; vector for key presses
(define arrow (vector ""))
(define key_detect
  (lambda ()
    (vector-ref arrow 0)))
; When certain keys are pressed, move their respective paddles with their respective directions
(ignore 
  (on-keydown! 
    (lambda (key)
      (begin 
        (vector-set! arrow 0 key)
        (cond 
          [(equal? (key_detect) "ArrowUp") (paddle_2_up)]
          [(equal? (key_detect) "ArrowDown") (paddle_2_down)]
          [(equal? (key_detect) "w") (paddle_1_up)]
          [(equal? (key_detect) "s") (paddle_1_down)]
          [else null])))))

; Change ball's direction
(define change_ball_dx
  (lambda ()
    (begin
      (vector-set! ball_dx 0 (* (vector-ref ball_dx 0) -1))
      (play-composition (blop 1000 3000 (dur 1 20))))))

; Scoring
(define get_p1_point
  (lambda ()
    (begin
      (vector-set! ball_x 0 middle)
      (vector-set! ball_y 0 (- (- border_bottom border_top) 110))
      (change_ball_dx)
      (vector-set! p1_score 0 (+ (vector-ref p1_score 0) 1)))))

(define get_p2_point
  (lambda ()
    (begin
      (vector-set! ball_x 0 middle)
      (vector-set! ball_y 0 (- (- border_bottom border_top) 110))
      (change_ball_dx)
      (vector-set! p2_score 0 (+ (vector-ref p2_score 0) 1)))))

; Paddle and Ball collisions
(define right_border_collisions
  (lambda ()
    ; If the ball is in between the paddle
    (if (and (> (vector-ref ball_y 0) (paddle_2_top)) (< (vector-ref ball_y 0) (paddle_2_bottom)))
             (change_ball_dx)
             (get_p1_point))))
(define left_border_collisions
  (lambda ()
    ; If the ball is in between the paddle
    (if (and (> (vector-ref ball_y 0) (paddle_1_top)) (< (vector-ref ball_y 0) (paddle_1_bottom)))
             (change_ball_dx)
             (get_p2_point))))

; Border collisions
(define border_checking
  (lambda ()
    (begin
      (vector-set! ball_x 0 (+ (vector-ref ball_x 0) (vector-ref ball_dx 0)))
      (vector-set! ball_y 0 (+ (vector-ref ball_y 0) (vector-ref ball_dy 0)))
      (cond
        [(< (vector-ref ball_y 0) (+ border_top ball_r)) (vector-set! ball_dy 0 (* (vector-ref ball_dy 0) -1))]
        [(> (vector-ref ball_y 0) (- border_bottom ball_r)) (vector-set! ball_dy 0 (* (vector-ref ball_dy 0) -1))]
        ; If the right edge of the ball touches the right edge of the border
        [(> (+ (vector-ref ball_x 0) ball_r) border_right) (right_border_collisions)]
        [(< (- (vector-ref ball_x 0) ball_r) border_left) (left_border_collisions)]
        ; four checks for borders, check if ball hits border, define window borders as paddles inside edges as top level
        [else null]))))
  
; Displaying the game
(ignore 
  (animate-with
    (lambda (time)
      (begin
        ; Draw blank background
        (draw-rectangle canv 0 0 canv_w canv_h "solid" "black")
        ; Draw game titles
        (draw-text canv "Pong" (- middle 60) 40 "solid" "white" "48px sans-serif")
        (draw-text canv "P1" (round (/ (- middle border_left) 2)) 80 "solid" "white" "48px sans-serif")
        (draw-text canv "P2" (round (/ (+ border_right middle) 2)) 80 "solid" "white" "48px sans-serif")
        ; Draw borders for game
        (draw-path canv (list (pair border_left border_top) (pair border_right border_top)) "outline" "red")
        (draw-path canv (list (pair border_right border_top) (pair border_right border_bottom)) "outline" "red")
        (draw-path canv (list (pair border_left border_bottom) (pair border_right border_bottom)) "outline" "red")
        (draw-path canv (list (pair border_left border_top) (pair border_left border_bottom)) "outline" "red")
        (draw-path canv (list (pair middle border_top) (pair middle border_bottom)) "outline" "red")
        ; Display scores
        (draw-text canv (number->string (vector-ref p1_score 0)) (round (/ (- middle border_left) 2)) 120 "solid" "white" "48px sans-serif")
        (draw-text canv (number->string (vector-ref p2_score 0)) (round (/ (+ border_right middle) 2)) 120 "solid" "white" "48px sans-serif")
        ; Paddles and Ball
        (draw-rectangle canv 15 (vector-ref paddle_1_y 0) 30 paddle_h "solid" "white")
        (draw-rectangle canv border_right (vector-ref paddle_2_y 0) 30 paddle_h "solid" "white")
        (draw-circle canv (vector-ref ball_x 0) (vector-ref ball_y 0) ball_r "solid" "white")
        ; Change ball's direction
        (border_checking)))))

; Display game
canv