(def (test-assert name p)
  (print (cons (if p 'pass (set failed? 'fail)) name)))

(defmacro (test-= name a b) `(test-assert ,name (= ,a ,b)))

(test-assert "gensyms are unique" (not (= (gensym) (gensym))))

(let (a (fn (k x1 x2 x3 x4 x5)
          (let (b (fn () (set k (- k 1)) (a k b x1 x2 x3 x4)))
            (if (< k 1) (+ (x4) (x5)) (b)))))
  (test-= "man or boy"
		  (a 10 (fn () 1) (fn () -1) (fn () -1) (fn () 1) (fn () 0)) -67))

(test-assert "or is lazy" (or t (error)))
(test-assert "and is lazy" (not (and nil (error))))
(test-= "or identity is nil" (or) nil)
(test-= "and identity is t" (and) t)

(def (fib n)
  (if (< n 2)
      n
    (+ (fib (- n 1)) (fib (- n 2)))))

(test-= "it computes 10th Fibonacci" (fib 10) 55)
(test-= "it computes 30th Fibonacci" (fib 30) 832040)

(def (ack m n)
  (if (< m 1)
      (+ n 1)
    (if (= n 0)
        (ack (- m 1) 1)
      (ack (- m 1) (ack m (- n 1))))))

(test-= "it computes Ackermann" (ack 3 7) 1021)

;; Quasiquotation
(test-= "unquote evaluates form" '(list 3 4) `(list ,(+ 1 2) 4))
(test-= "it quotes unquote" '(list a 'a) (let (name 'a) `(list ,name ',name)))
(test-= "unquote-splicing works" '(a 3 4 5 6 b) `(a ,(+ 1 2) ,@(list 4 5 6) b))
(test-= "can unquote-splicing nil"
		'((foo 7) . cons) `((foo ,(- 10 3)) ,@(cdr '(c)) . ,(car '(cons))))

(test-= "cons* works" (cons* 1 2 3) '(1 2 . 3))
(test-= "single element cons* is identity" (cons* 0) 0)

(if failed? (fail))
