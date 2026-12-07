; This is free software for the public good of a permacomputer hosted at
; permacomputer.com, an always-on computer by the people, for the people.
; One which is durable, easy to repair, & distributed like tap water
; for machine learning intelligence.
;
; The permacomputer is community-owned infrastructure optimized around
; four values:
;
;   TRUTH      First principles, math & science, open source code freely distributed
;   FREEDOM    Voluntary partnerships, freedom from tyranny & corporate control
;   HARMONY    Minimal waste, self-renewing systems with diverse thriving connections
;   LOVE       Be yourself without hurting others, cooperation through natural law
;
; This software contributes to that vision by enabling code execution across 42+ programming languages through a unified interface, accessible to all.
; Code is seeds to sprout on any abandoned technology.

; Lumbda QR: lumbda's C tier has no FFI and no QR library, so its native
; way to make a QR code is to encode one in lumbda itself. This is a full
; QR version 1-L encoder (byte mode, Reed-Solomon over GF(256), function
; patterns, zigzag placement, mask + BCH format bits). No subprocesses.

(define qr-text "unsandbox-qr-ok")
(define qr-size 21)          ; version 1
(define qr-data-cw 19)       ; version 1-L data codewords
(define qr-ecc-cw 7)         ; version 1-L error correction codewords
(define qr-mask 1)          ; libqrencode picks mask 1 for this payload; output matches it bit for bit

; ---- GF(256) arithmetic, primitive polynomial x^8+x^4+x^3+x^2+1 (0x11d) ----
(define gf-exp (make-vector 512 0))
(define gf-log (make-vector 256 0))
(let loop ((i 0) (x 1))
  (when (< i 255)
    (vector-set! gf-exp i x)
    (vector-set! gf-log x i)
    (let ((nx (* x 2)))
      (loop (+ i 1) (if (>= nx 256) (bitwise-xor nx 285) nx)))))
(do ((i 255 (+ i 1))) ((= i 512))
  (vector-set! gf-exp i (vector-ref gf-exp (- i 255))))

(define (gf-mul a b)
  (if (or (= a 0) (= b 0))
      0
      (vector-ref gf-exp (+ (vector-ref gf-log a) (vector-ref gf-log b)))))

; Generator polynomial prod_{i<n} (x - a^i), coefficients high degree first.
(define (rs-generator n)
  (let loop ((i 0) (g (list 1)))
    (if (= i n)
        g
        (let ((root (vector-ref gf-exp i)))
          ; g * (x + root): shift g left and xor in g * root
          (loop (+ i 1)
                (map bitwise-xor
                     (append g (list 0))
                     (cons 0 (map (lambda (c) (gf-mul c root)) g))))))))

; Remainder of data(x) * x^n divided by the generator.
(define (rs-remainder data n)
  (let ((gen (cdr (rs-generator n))))
    (let loop ((ds data) (rem (make-list n 0)))
      (if (null? ds)
          rem
          (let ((factor (bitwise-xor (car ds) (car rem))))
            (loop (cdr ds)
                  (map (lambda (r g) (bitwise-xor r (gf-mul g factor)))
                       (append (cdr rem) (list 0))
                       gen)))))))

; ---- Data codewords: mode 0100, 8-bit count, bytes, terminator, pad ----
(define (int->bits v len)
  (let loop ((i (- len 1)) (acc '()))
    (if (< i 0)
        (reverse acc)
        (loop (- i 1) (cons (bitwise-and (arithmetic-shift v (- i)) 1) acc)))))

(define (bits->bytes bits)
  (let loop ((bs bits) (n 0) (acc 0) (out '()))
    (cond ((null? bs) (reverse out))
          ((= n 7) (loop (cdr bs) 0 0 (cons (+ (* acc 2) (car bs)) out)))
          (else (loop (cdr bs) (+ n 1) (+ (* acc 2) (car bs)) out)))))

(define (data-codewords text)
  (let* ((bytes (map char->integer (string->list text)))
         (cap (* qr-data-cw 8))
         (bits (append (int->bits 4 4)
                       (int->bits (length bytes) 8)
                       (apply append (map (lambda (b) (int->bits b 8)) bytes))))
         (bits (append bits (make-list (min 4 (- cap (length bits))) 0)))
         (bits (append bits (make-list (modulo (- 8 (modulo (length bits) 8)) 8) 0)))
         (cws (bits->bytes bits)))
    (let pad ((cws cws) (p 236))
      (if (>= (length cws) qr-data-cw)
          cws
          (pad (append cws (list p)) (if (= p 236) 17 236))))))

; ---- Matrix ----
(define modules (make-vector (* qr-size qr-size) 0))
(define is-func (make-vector (* qr-size qr-size) #f))
(define (mod-ref x y) (vector-ref modules (+ (* y qr-size) x)))
(define (func? x y) (vector-ref is-func (+ (* y qr-size) x)))
(define (set-func! x y dark)
  (vector-set! modules (+ (* y qr-size) x) (if dark 1 0))
  (vector-set! is-func (+ (* y qr-size) x) #t))

(define (draw-finder! cx cy)
  (do ((dy -4 (+ dy 1))) ((> dy 4))
    (do ((dx -4 (+ dx 1))) ((> dx 4))
      (let ((x (+ cx dx)) (y (+ cy dy))
            (d (max (abs dx) (abs dy))))
        (when (and (>= x 0) (< x qr-size) (>= y 0) (< y qr-size))
          (set-func! x y (and (not (= d 2)) (not (= d 4)))))))))

(define (format-bits mask)
  ; ECC level L = 01, then BCH(15,5) with generator 0x537, masked by 0x5412
  (let* ((data (+ (* 1 8) mask))
         (rem (let loop ((i 0) (r data))
                (if (= i 10)
                    r
                    (loop (+ i 1)
                          (bitwise-xor (* r 2)
                                       (* (bitwise-and (arithmetic-shift r -9) 1) 1335)))))))
    (bitwise-xor (+ (* data 1024) rem) 21522)))

(define (bit-of v i) (= (bitwise-and (arithmetic-shift v (- i)) 1) 1))

(define (draw-format! mask)
  (let ((bits (format-bits mask)))
    (do ((i 0 (+ i 1))) ((> i 5)) (set-func! 8 i (bit-of bits i)))
    (set-func! 8 7 (bit-of bits 6))
    (set-func! 8 8 (bit-of bits 7))
    (set-func! 7 8 (bit-of bits 8))
    (do ((i 9 (+ i 1))) ((> i 14)) (set-func! (- 14 i) 8 (bit-of bits i)))
    (do ((i 0 (+ i 1))) ((> i 7)) (set-func! (- qr-size 1 i) 8 (bit-of bits i)))
    (do ((i 8 (+ i 1))) ((> i 14)) (set-func! 8 (+ (- qr-size 15) i) (bit-of bits i)))
    (set-func! 8 (- qr-size 8) #t)))

(define (draw-function-patterns!)
  (do ((i 0 (+ i 1))) ((= i qr-size))
    (set-func! 6 i (even? i))
    (set-func! i 6 (even? i)))
  (draw-finder! 3 3)
  (draw-finder! (- qr-size 4) 3)
  (draw-finder! 3 (- qr-size 4))
  ; reserve format areas (overwritten with real bits below)
  (draw-format! 0))

(define (place-codewords! cws)
  (let* ((bytes (list->vector cws))
         (total (* 8 (vector-length bytes)))
         (i 0))
    (let col-loop ((right (- qr-size 1)))
      (when (>= right 1)
        (let ((right (if (= right 6) 5 right)))
          (do ((vert 0 (+ vert 1))) ((= vert qr-size))
            (do ((j 0 (+ j 1))) ((= j 2))
              (let* ((x (- right j))
                     (upward (= (bitwise-and (+ right 1) 2) 0))
                     (y (if upward (- qr-size 1 vert) vert)))
                (when (and (not (func? x y)) (< i total))
                  (vector-set! modules (+ (* y qr-size) x)
                               (bitwise-and
                                (arithmetic-shift (vector-ref bytes (quotient i 8))
                                                  (- (- 7 (modulo i 8))))
                                1))
                  (set! i (+ i 1))))))
          (col-loop (- right 2)))))))

(define (mask-hit? mask x y)
  (case mask
    ((0) (= (modulo (+ x y) 2) 0))
    ((1) (= (modulo y 2) 0))
    ((2) (= (modulo x 3) 0))
    ((3) (= (modulo (+ x y) 3) 0))
    ((4) (= (modulo (+ (quotient x 3) (quotient y 2)) 2) 0))
    ((5) (= (+ (modulo (* x y) 2) (modulo (* x y) 3)) 0))
    ((6) (= (modulo (+ (modulo (* x y) 2) (modulo (* x y) 3)) 2) 0))
    (else (= (modulo (+ (modulo (+ x y) 2) (modulo (* x y) 3)) 2) 0))))

(define (apply-mask! mask)
  (do ((y 0 (+ y 1))) ((= y qr-size))
    (do ((x 0 (+ x 1))) ((= x qr-size))
      (when (and (not (func? x y)) (mask-hit? mask x y))
        (vector-set! modules (+ (* y qr-size) x)
                     (- 1 (mod-ref x y)))))))

; ---- Encode ----
(define data (data-codewords qr-text))
(define ecc (rs-remainder data qr-ecc-cw))
(draw-function-patterns!)
(place-codewords! (append data ecc))
(apply-mask! qr-mask)
(draw-format! qr-mask)

; Render rows (two-space "#" blocks), counting each emitted row.
(define rows
  (let loop ((y 0) (count 0))
    (if (= y qr-size)
        count
        (begin
          (do ((x 0 (+ x 1))) ((= x qr-size))
            (display (if (= (mod-ref x y) 1) "##" "  ")))
          (newline)
          (loop (+ y 1) (+ count 1))))))

(display (string-append "QR:" qr-text ":ROWS:" (number->string rows)))
(newline)
