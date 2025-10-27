; cl-user>(solve)
; (#(4 4 4 2 1 1 1 1 0 4 5 3 0 5 3 2)
;  (((0 2) 12 15) ((1 3) 7 11) ((1 5) 6 10) ((4 2) 0 3) ((5 3) 13 14) ((0 4) 8 9)
;   ((1 1) 4 5) ((4 4) 1 2)))


;; board geometry: a domino can be put in a slot
(defvar *slots*
        (list '(0 1) '(1 2)
              '(3 4) '(4 5)
              '(6 7) '(7 8) '(8 9)
              '(10 11) '(11 12)
              '(13 14) '(14 15)
              '(0 3) '(1 4) '(2 5)
              '(3 6) '(4 7) '(5 8)
              '(6 10) '(7 11) '(8 12)
              '(10 13) '(11 14) '(12 15)))

;; dominoes available
(defvar *all-dominoes*
        (list '(5 1) '(3 1) '(1 1) '(4 2)
              '(0 4) '(4 4) '(5 3) '(0 2)))

;; tags for each cell in the board (considered as a vector)
(defvar *tags*
        (vector 'purple 'purple 'purple
          'pink 'pink 'aqua
          'pink 'pink 'aqua nil
          'yellow 'blue 'blue
          'yellow 'green 'green))

;; constraints on colored cells
(defparameter *constraints*
              '((purple same)
                (pink sum 5)
                (aqua sum 1)
                (yellow same)
                (blue sum 3)
                (green sum 5)))

;;; HELPERS

(defun split-cells-by-color (board)
  "Return an alist of (color . list-of-values) for BOARD."
  (let ((result (make-hash-table :test 'equal)))
    (loop for i from 0 below (length board)
          for color = (aref *tags* i)
          for value = (aref board i)
            when color
          do (setf (gethash color result)
               (cons value (gethash color result))))
    (let ((alist '()))
      (maphash (lambda (key value)
                 (push (cons key (reverse value)) alist))
               result)
      alist)))

;;; TEST FUNCTIONS FOR CONSTRAINTS

(defun same (values)
  "Check if all non-nil VALUES are the same. Passes if all are nil."
  (let* ((filtered (remove nil values)))
    (or (null filtered)
        (every (lambda (v) (equal v (first filtered))) filtered))))

(defun sum (values target)
  "If all values are nil, passes. If any value is nil, sum of non-nil elements must be < target.
   Else, sum of all elements must be = target."
  (cond
   ((or (null values) (every #'null values)) t) ; all values are nil, pass
   ((some #'null values)
     (<= (reduce #'+ (remove nil values) :initial-value 0) target))
   (t
     (= (reduce #'+ values :initial-value 0) target))))

;;; CONFORMITY CHECKING

(defun conforming? (board)
  "Check if BOARD conforms to all constraints."
  (let ((cells-by-color (split-cells-by-color board)))
    (loop for (color test-fn . args) in *constraints*
          for values = (cdr (assoc color cells-by-color))
            always (apply test-fn values args))))


(defun can-place? (domino slot board)
  "Test if placing DOMINO in SLOT on BOARD conforms to constraints."
  (let ((new-board (copy-seq board)))
    (setf (aref new-board (first slot)) (first domino)
      (aref new-board (second slot)) (second domino))
    (conforming? new-board)))

(defun solve ()
  "Find a valid arrangement of dominoes on the board."
  (labels ((solve-recursive (board remaining-dominoes available-slots placements)
                            (if (null remaining-dominoes)
                                (if (conforming? board)
                                    (list board placements)
                                    nil)
                                (loop for slot in available-slots
                                      for cell1 = (aref board (first slot))
                                      for cell2 = (aref board (second slot))
                                        when (and (null cell1) (null cell2))
                                      do (loop for domino in remaining-dominoes
                                               do (let ((orientations (list domino (list (second domino) (first domino)))))
                                                    (loop for orientation in orientations
                                                            when (can-place? orientation slot board)
                                                          do (let* ((new-board (copy-seq board))
                                                                    (new-remaining (remove domino remaining-dominoes :count 1))
                                                                    (new-available (remove-conflicting-slots slot available-slots))
                                                                    (new-placements (cons (cons orientation slot) placements)))
                                                               (setf (aref new-board (first slot)) (first orientation)
                                                                 (aref new-board (second slot)) (second orientation))
                                                               (let ((result (solve-recursive new-board new-remaining new-available new-placements)))
                                                                 (when result
                                                                       (return-from solve-recursive result))))))))))

           (remove-conflicting-slots (used-slot remaining-slots)
                                     "Remove slots that share cells with USED-SLOT."
                                     (let ((cell1 (first used-slot))
                                           (cell2 (second used-slot)))
                                       (remove-if (lambda (slot)
                                                    (or (member cell1 slot)
                                                        (member cell2 slot)))
                                           remaining-slots))))

    (solve-recursive (make-array 16 :initial-element nil) *all-dominoes* *slots* '())))