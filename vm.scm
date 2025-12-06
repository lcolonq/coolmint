;; (use-modules
;;   (srfi srfi-9)
;;   (srfi srfi-1)
;;   (ice-9 textual-ports))

(define +regsize+ 2187)

(define +s3-size+ 5)
(define-record-type <s3>
  (make-s3 index buf)
  s3?
  (index s3-index set-s3-index!) (buf s3-buf))
(define (init-s3) (make-s3 0 (make-vector +s3-size+ 0)))
(define (s3-get idx s3)
  (vector-ref (s3-buf s3) (modulo idx +s3-size+)))
(define (s3-peek off s3)
  (s3-get (- (s3-index s3) (+ off 1)) s3))
(define (push-s3! v s3)
  (vector-set! (s3-buf s3) (s3-index s3) v)
  (set-s3-index! s3 (modulo (+ 1 (s3-index s3)) +s3-size+)))
(define (pop-s3! s3)
  (set-s3-index! s3 (modulo (- (s3-index s3) 1) +s3-size+))
  (vector-ref (s3-buf s3) (s3-index s3)))

(define-record-type <scales>
  (make-scales left right)
  scales?
  (left scales-left set-scales-left!)
  (right scales-right set-scales-right!))
(define (init-scales) (make-scales '() '()))
(define (maybe-spill-scales! s)
  (let* ( (lenl (length (scales-left s)))
          (lenr (length (scales-right s))))
    (cond
      ((> lenl (+ lenr 3)) (set-scales-left! s (drop (scales-left s) (- lenl lenr))))
      ((> lenr (+ lenl 3)) (set-scales-right! s (drop (scales-right s) (- lenr lenl)))))))
(define (push-scales-left! x s)
  (set-scales-left! s (cons x (scales-left s)))
  (maybe-spill-scales! s))
(define (push-scales-right! x s)
  (set-scales-right! s (cons x (scales-right s)))
  (maybe-spill-scales! s))

(define-record-type <vm>
  (make-vm
    inputs
    repeat
    ra rb rc rd
    scales s3)
  vm?
  (inputs vm-inputs)
  (repeat vm-repeat set-vm-repeat!)
  (ra vm-ra set-vm-ra!) (rb vm-rb set-vm-rb!) (rc vm-rc set-vm-rc!) (rd vm-rd set-vm-rd!)
  (scales vm-scales set-vm-scales!) (s3 vm-s3 set-vm-s3!))
(define (init-vm inputs) (make-vm inputs '() 0 0 0 0 (init-scales) (init-s3)))

(define (ternary-pad xs)
  (if (< (length xs) 7)
    (ternary-pad (cons 0 xs))
    xs))
(define (number->ternary num)
  (define (go acc x)
    (if (= x 0)
      acc
      (go (cons (modulo x 3) acc) (quotient x 3))))
  (ternary-pad (go '() num)))
(define (ternary->number ter)
  (define (go acc m ts)
    (if (null? ts)
      acc
      (go (+ acc (* (car ts) m)) (* m 3) (cdr ts))))
  (go 0 1 (reverse ter)))
(define (ternary-reverse x) (ternary->number (reverse (number->ternary x))))

(define (step vm ins)
  (cond
    ((equal? ins "♈")
      (push-s3! (list-ref (vm-inputs vm) (vm-rb vm)) (vm-s3 vm)))
    ((equal? ins "♉") (push-s3! 0 (vm-s3 vm)))
    ((equal? ins "♊") (set-vm-repeat! vm (s3-peek 1 (vm-s3 vm))))
    ((equal? ins "♋")
      (set-vm-rc! vm (modulo (- (vm-rc vm) (s3-peek 0 (vm-s3 vm))) +regsize+))
      (set-vm-ra! vm (modulo (+ (vm-ra vm) 1) +regsize+)))
    ((equal? ins "♌")
      (push-scales-left! (vm-ra vm) (vm-scales vm)))
    ((equal? ins "♍")
      (set-vm-rd! vm (vm-ra vm))
      (set-vm-ra! vm 0))
    ((equal? ins "^")
      (let* ( (s1 (scales-left (vm-scales vm)))
              (s2 (scales-right (vm-scales vm)))
              (hilo
                (cond
                  ((and (null? s1) (null? s2)) (error "balancing empty scales"))
                  ((= (length s1) (length s2)) (error "balancing equal scales"))
                  ((> (length s2) (length s1)) (list s2 s1 set-scales-right! set-scales-left!))
                  (#t (list s1 s2 set-scales-left! set-scales-right!))))
              (hi (car hilo)) (lo (cadr hilo))
              (set-hi! (caddr hilo)) (set-lo! (cadddr hilo)))
        (set-hi! (vm-scales vm) (cdr hi))
        (set-lo! (vm-scales vm) (cons (car hi) lo))
        (maybe-spill-scales! (vm-scales vm))))
    ((equal? ins "♎")
      (let* ( (s1 (scales-left (vm-scales vm)))
              (s2 (scales-right (vm-scales vm))))
        (cond
          ((and (null? s1) (null? s2)) (error "unbalancing empty scales"))
          ((= (length s1) (length s2)) (error "unbalancing equal scales"))
          ((or (null? s2) (> (length s2) (length s1)))
            (set-vm-rb! vm (car s1))
            (set-scales-left! (vm-scales vm) (cdr s1)))
          (#t
            (set-vm-rb! vm (car s2))
            (set-scales-right! (vm-scales vm) (cdr s2)))))
      (maybe-spill-scales! (vm-scales vm)))
    ((equal? ins "♏")
      (let ( (s1 (scales-left (vm-scales vm)))
             (s2 (scales-right (vm-scales vm))))
        (when (or (null? s1) (null? s2)) (error "mixing empty scales"))
        (set-vm-rc! vm (modulo (* (car s1) (car s2)) +regsize+))))
    ((equal? ins "♐")
      (push-s3! (vm-rb vm) (vm-s3 vm)))
    ((equal? ins "♑")
      (push-s3! (ternary-reverse (vm-rd vm)) (vm-s3 vm)))
    ((equal? ins "♒")
      (set-vm-rd! vm (pop-s3! (vm-s3 vm))))
    ((equal? ins "♓")
      (push-scales-left! (pop-s3! (vm-s3 vm)) (vm-scales vm)))
    ((equal? ins "⏚")
      (push-scales-right! (ternary-reverse (vm-rd vm)) (vm-scales vm)))
    ((equal? ins "©")
      (let ( (b (vm-rb vm))
             (c (vm-rc vm)))
        (set-vm-rb! vm c)
        (set-vm-rc! vm b)))
    (#t (error (string-append "unknown instruction: " ins))))
  vm)

(define (run vm prog)
  (unless (null? prog)
    (if (null? (vm-repeat vm))
      (step vm (car prog))
      (begin
        (while (> (vm-repeat vm) 0)
          (set-vm-repeat! vm (- (vm-repeat vm) 1))
          (step vm (car prog)))
        (set-vm-repeat! vm '())))
    (run vm (cdr prog)))
  vm)

(define (run-fresh prog inputs)
  (let ((vm (init-vm inputs)))
    (run vm prog)
    (s3-peek 0 (vm-s3 vm))
    ))

(define (repeat n x)
  (if (= n 0) '() (cons x (repeat (- n 1) x))))
(define (assemble-ins ins)
  (cond
    ;; finish puts B atop R3
    ((eq? ins 'finish)
      (list "♐"))
    ;; (const x) puts x in B
    ((and (list? ins) (eq? (car ins) 'const))
      (append
        '("♍") ;; clear A
        (repeat (cadr ins) "♋") ;; put the constant into A
        '("♌" "⏚" "⏚" "♎" "⏚" "⏚")))
    ;; inp i puts the input at index B in B
    ((eq? ins 'inp)
      (list "♈" "♓" "♐" "♈" "♒" "♑" "♒" "⏚" "♓" "♎" "♓" "♓"))
    ;; take value in B, push it to S1 and S2
    ((eq? ins 'push)
      (list "♐" "♓" "♐" "♒" "♑" "♒" "⏚"))
    ;; pop S1 and S2 into B
    ((eq? ins 'pop)
      (list "♓" "♎" "♓" "♓"))
    ;; pop two things from the stack, add them, and put the result in B
    ((eq? ins 'add)
      (list
        "♓" "♎" "©" "♎" "♓" ;; put top of stack in C, next in B
        "♍" ;; clear A
        "♐" "©" "♐" ;; push C and B to S3
        "♊" "♋" ;; add one operand to A
        "♉" "♊" "♋" ;; add other operand to A
        "♌" "⏚" "⏚" "♎" "⏚" "⏚" ;; move A to B
        ))
    ;; pop two things from the stack, and subtract the first thing from the second. put the result in B
    ((eq? ins 'sub)
      (list
        "♍" ;; clear A
        "♋" ;; increment A once
        "♓" "♎" "©" "♎" "♓" ;; put top of stack in C, next in B
        "♐" "♋" ;; push B and subtract from C
        "©" ;; put C in B
        ))
    ((eq? ins 'mul)
      (list
        "♓" "♎" "©" "♎" "♓" ;; put top of stack in C, next in B
        "♐" "♐" "♓" "♓" ;; put B twice in S1
        "©" "♐" "♒" "♑" "♒" "⏚" ;; put C once in S2
        "♏" ;; multiply and place the result in C
        "♓" "♎" "♓" ;; rebalance stacks
        "©" ;; place C in B
        ))
    ))

(define (assemble inss)
  (apply append (map assemble-ins inss)))

(define +symbol-indices+
  '( (a .  0) (b .  1) (c .  2) (d .  3) (e .  4) (f .  5) (g .  6) (h .  7) (i .  8) (j .  9) (k . 10) (l . 11) (m . 12)
     (n . 13) (o . 14) (p . 15) (q . 16) (r . 17) (s . 18) (t . 19) (u . 20) (v . 21) (w . 22) (x . 23) (y . 24) (z . 25)))

(define (compile-expr expr)
  (cond
    ((number? expr) `((const ,expr) push))
    ((symbol? expr) `((const ,(assoc-ref +symbol-indices+ expr)) inp push))
    ((list? expr)
      (let ((op (car expr)))
        (cond
          ((eq? op '+) (append (compile-expr (cadr expr)) (compile-expr (caddr expr)) '(add push)))
          ((eq? op '-) (append (compile-expr (caddr expr)) (compile-expr (cadr expr)) '(sub push)))
          ((eq? op '*) (append (compile-expr (cadr expr)) (compile-expr (caddr expr)) '(mul push))))))))
(define (compile expr)
  (assemble
    (append
      (compile-expr expr)
      '(finish))))

(define (random-subexpr state sz)
  (let ((ops '(+ - *)))
    (cond
      ((<= sz 0)
        (if (= 0 (random 2 state))
          (list-ref (map car +symbol-indices+) (random 26 state))
          (random 8 state)))
      (#t (list (list-ref ops (random (length ops) state)) (random-subexpr state (- sz 1)) (random-subexpr state (- sz 1)))))))
(define (random-expr seed sz)
  (let ((rst (seed->random-state seed)))
    (random-subexpr rst sz)))

(define (test-native-subst inp e)
  (cond
    ((symbol? e) (assoc-ref inp e))
    ((list? e) 
      (list
        (car e)
        (test-native-subst inp (cadr e))
        (test-native-subst inp (caddr e))))
    (#t e)))
(define (test-native-eval-expr inp e)
  (modulo
    (eval (test-native-subst inp e) (interaction-environment))
    +regsize+))

(define (part1-generate-input-and-answer seed)
  (let* ( (expr (random-expr seed 10))
          (prog (compile expr))
          (rst (seed->random-state seed))
          (mapping (map (lambda (p) (cons (car p) (random 81 rst))) +symbol-indices+))
          (input (map cdr mapping))
          (answer (run-fresh prog input))
          (expected (test-native-eval-expr mapping expr)))
    (unless (= answer expected)
      (error (string-append "Bad expression evaluation! Expected " (number->string expected) ", got " (number->string answer))))
    (cons
      (string-append
        "sigils: " (string-join prog "") "\n"
        "runestones: " (string-join (map number->string input) ",") "\n")
      (number->string answer))))

(define (solve-part1)
  (let* ( (inp (call-with-input-file "input1.txt" get-string-all))
          (sp (string-split inp #\newline))
          (sigils (map (lambda (x) (list->string (list x))) (string->list (car sp))))
          (inputs (map string->number (string-split (cadr sp) #\,))))
    (run-fresh sigils inputs)))

(define (part2-generate-input-and-answer tid)
  (let* ( (expr (random-expr tid 5))
          (s (format #f "~a" expr)))
    (cons s s)))

(define (part2-check actual expected)
  (let* ( (eexpr (read (open-input-string expected)))
          (mapping (map (lambda (p) (cons (car p) (random 81))) +symbol-indices+))
          (input (map cdr mapping))
          (sigils (map (lambda (x) (list->string (list x))) (string->list actual)))
          (actualresult (run-fresh sigils input))
          (expectedresult (test-native-eval-expr mapping eexpr)))
    (= actualresult expectedresult)))

(define (solve-part2)
  (let* ( (inp (call-with-input-file "input2.txt" get-string-all))
          (expr (read (open-input-string inp))))
    (string-join (compile expr) "")))
