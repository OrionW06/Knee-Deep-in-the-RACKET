#lang racket

(require "wad.rkt")

(provide (all-defined-out))

(define (point-on-side-of-node? px py n)
  (let* ([nx (node-x n)]
         [ny (node-y n)]
         [ndx (node-dx n)]
         [ndy (node-dy n)]
         [dx (- px nx)]
         [dy (- py ny)]
         [cross (- (* dx ndy) (* dy ndx))])
    (if (> cross 0)
        'left
        'right)))

(define SUBSECTOR-BIT #x8000)

(define (is-subsector? child-idx)
  (not (= (bitwise-and child-idx SUBSECTOR-BIT) 0)))

(define (get-subsector-index child-idx)
  (bitwise-and child-idx (bitwise-not SUBSECTOR-BIT)))

(define (traverse-bsp m px py subsector-fn)
  (define nodes (map-data-nodes m))
  (define num-nodes (vector-length nodes))

  (if (= num-nodes 0)
      (subsector-fn 0)
      (let loop ([node-idx (- num-nodes 1)])
        (if (is-subsector? node-idx)
            (subsector-fn (get-subsector-index node-idx))
            (let* ([n (vector-ref nodes node-idx)]
                   [side (point-on-side-of-node? px py n)]
                   [first-child (if (eq? side 'right) (node-child-right n) (node-child-left n))]
                   [second-child (if (eq? side 'right) (node-child-left n) (node-child-right n))]
                   [res1 (loop first-child)])
              (if (eq? res1 'stop)
                  'stop
                  (loop second-child)))))))

(define (find-player-start m)
  (define p1-thing
    (for/first ([t (in-list (map-data-things m))]
                #:when (= (thing-type t) 1))
      t))
  (if p1-thing
      (values (exact->inexact (thing-x p1-thing))
              (exact->inexact (thing-y p1-thing))
              (* (/ (thing-angle p1-thing) 180.0) pi))
      (values 0.0 0.0 0.0)))
