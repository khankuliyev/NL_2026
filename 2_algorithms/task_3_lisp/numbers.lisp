;; Каждая запись хранит значение и выражение, из которого оно получено.
(defun operations (a b)
  (let ((x (car a)) (y (car b)) (ex (cdr a)) (ey (cdr b)))
    (remove nil
      (list (cons (+ x y) (format nil "(~a + ~a)" ex ey))
            (cons (* x y) (format nil "(~a * ~a)" ex ey))
            (when (> x y) (cons (- x y) (format nil "(~a - ~a)" ex ey)))
            (when (> y x) (cons (- y x) (format nil "(~a - ~a)" ey ex)))
            (when (zerop (mod x y))
              (cons (/ x y) (format nil "(~a / ~a)" ex ey)))
            (when (zerop (mod y x))
              (cons (/ y x) (format nil "(~a / ~a)" ey ex)))))))

(defun solve-numbers (numbers target)
  (let ((best nil) (count 0))
    (labels ((search-values (items)
               ;; Проверяем и частичные выражения: все числа использовать не обязательно.
               (dolist (item items)
                 (incf count)
                 (when (or (null best)
                           (< (abs (- (car item) target))
                              (abs (- (car best) target))))
                   (setf best item))
                 (when (= (car item) target) (throw 'found t)))
               (loop for tail on items
                     for a = (car tail) do
                 (loop for b in (cdr tail) do
                   (let ((rest (remove b (remove a items :count 1 :test #'eq)
                                       :count 1 :test #'eq)))
                     (dolist (result (operations a b))
                       (search-values (cons result rest))))))))
      (catch 'found
        (search-values (mapcar (lambda (n) (cons n (write-to-string n))) numbers)))
      (values best count))))

(defun read-numbers (line)
  (let ((*read-eval* nil))
    (with-input-from-string (stream line)
      (loop for value = (read stream nil :end)
            until (eq value :end) collect value))))

(defun main ()
  (handler-case
      (let* ((args (cdr sb-ext:*posix-argv*))
             (values (if args
                         (mapcar (lambda (s) (parse-integer s :junk-allowed nil)) args)
                         (progn
                           (format t "Введите 6 чисел и цель через пробел: ")
                           (finish-output)
                           (read-numbers (read-line))))))
        (unless (and (= (length values) 7)
                     (every (lambda (n) (and (integerp n) (> n 0))) values))
          (error "Нужны шесть натуральных чисел и натуральная цель"))
        (multiple-value-bind (best count)
            (solve-numbers (subseq values 0 6) (seventh values))
          (format t "~a = ~a~%" (cdr best) (car best))
          (format t "Отклонение от цели: ~a~%" (abs (- (car best) (seventh values))))
          (format t "Рассмотрено вариантов: ~a~%" count)))
    (error (e)
      (format *error-output* "Ошибка: ~a~%" e)
      (sb-ext:exit :code 1))))

(main)
