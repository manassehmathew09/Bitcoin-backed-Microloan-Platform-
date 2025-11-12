(define-constant ERR-NOT-FOUND (err u404))

(define-data-var counter uint u0)

(define-public (get-counter)
    (ok (var-get counter)))

(define-public (increment)
    (ok (var-set counter (+ (var-get counter) u1))))