#lang racket

(struct node (root left right) #:transparent)

(define (insert-bt val tree)
  (cond
    ((null? tree)
     (make-tree val '() '()))
    ((< val (node-root tree))
     (make-tree (node-root tree) (insert-bt val (node-left tree)) (node-right tree)))
    ((> val (node-root tree))
     (make-tree (node-root tree) (node-left tree) (insert-bt val (node-right tree))))
    (else tree)))

(define (make-tree root left right)
  (node root left right))


(define (list->tree l)
  (let loop
    ((l l)
     (acc '()))
    (if (null? l)
        acc
        (loop (cdr l) (insert-bt (car l) acc)))))

(define (sort tree)
  (if (null? tree)
      '()
      (append (sort (node-left tree))
              (list (node-root tree))
              (sort (node-right tree)))))



;; avl tree

(struct avl-node (root left right height) #:transparent)

(define (height n)
  (if (and n (avl-node? n))
      (avl-node-height n)
      -1))


(define (rot-clockwise n)
  (let* ((x (avl-node-left n))
         (t2 (avl-node-right x))
         (new-y (avl-node (avl-node-root n)
                          t2
                          (avl-node-right n)
                          (+ 1 (max (height t2)
                                    (height (avl-node-right n))))))
         (new-x (avl-node (avl-node-root x)
                          (avl-node-left x)
                          new-y
                          (+ 1 (max (height (avl-node-left x))
                                    (height new-y))))))
    new-x))

(define (rot-counter-clockwise n)
  (let*
      ((y (avl-node-right n))
       (t2 (avl-node-left y))
       (new-x (avl-node (avl-node-root n)
                        (avl-node-left n)
                        t2
                        (+ 1 (max (height (avl-node-left n))
                                  (height t2)))))
       (new-y (avl-node (avl-node-root y)
                        new-x
                        (avl-node-right y)
                        (+ 1 (max (height new-x)
                                  (height (avl-node-right y)))))))
    new-y))

(define (balance-factor n)
  (if (and n (avl-node? n))
      (- (height (avl-node-left n)) (height (avl-node-right n)))
      0))

(define (avl-insert k n)
  (cond
    ((null? n) (avl-node k '() '() 0))
    ((< k (avl-node-root n))
     (let*
       ((ancestor-node (avl-insert k (avl-node-left n)))
        (left-inserted
         (avl-node
          (avl-node-root n)
          ancestor-node
          (avl-node-right n)
          (+ 1 (max (height ancestor-node)
                    (height (avl-node-right n))))))
        (balance (balance-factor left-inserted)))
       (cond ((and (> balance 1) ( < k (avl-node-root (avl-node-left left-inserted))))
              (rot-clockwise left-inserted))
             
             ((and (> balance 1) (> k (avl-node-root left-inserted)))
              (rot-clockwise (avl-node
                              (avl-node-root left-inserted)
                              (rot-counter-clockwise (avl-node-left left-inserted))
                              (avl-node-right left-inserted)
                              (height left-inserted))))
             (else
              left-inserted))))
     ((> k (avl-node-root n))  
      (let*
        ((ancestor-node (avl-insert k (avl-node-right n)))
         (right-inserted
          (avl-node
           (avl-node-root n)
           (avl-node-left n)
           ancestor-node
           (+ 1 (max (height ancestor-node)
                     (height (avl-node-left n))))))
         (balance (balance-factor right-inserted)))
        (cond ((and (< balance -1) (> k (avl-node-root (avl-node-right right-inserted))))
               (rot-counter-clockwise right-inserted))
              ((and (< balance -1) (< k (avl-node-root (avl-node-right right-inserted))))
               (rot-counter-clockwise (avl-node
                                          (avl-node-root right-inserted)
                                          (avl-node-left right-inserted)
                                          (rot-clockwise (avl-node-right right-inserted))
                                          (height right-inserted))))
              (else
               right-inserted))))
    (else n)))

(define (list->avltree l)
  (let loop
    ((l l) (acc '()))
    (if (null? l)
        acc
        (loop (cdr l) (avl-insert (car l) acc)))))

(define test-tree (list->avltree '(7 29 8 17 100 58 27 1 0)))

(define (treesort tree)
  (if (null? tree)
      '()
      (append
       (treesort (avl-node-left tree))
       (list (avl-node-root tree))
       (treesort (avl-node-right tree)))))

(define (avl-search n key)
  (cond
    ((null? n)
     #f)
    ((= (avl-node-root n) key)
     #t)
    ((< (avl-node-root n) key)
     (avl-search (avl-node-right n) key))
    (else
     (avl-search (avl-node-left n) key))))





    


     






    








