; Lumbda Fibonacci test, using only forms exercised by test/qr.lsp.

(define (fib n)
  (if (<= n 1)
      n
      (+ (fib (- n 1)) (fib (- n 2)))))

(do ((i 0 (+ i 1))) ((> i 10))
  (begin
    (display (string-append "fib(" (number->string i) ") = " (number->string (fib i))))
    (newline)))
