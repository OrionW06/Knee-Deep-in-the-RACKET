#lang racket

(require "wad.rkt" "bsp.rkt" racket/gui)

(provide (all-defined-out))

(define SCREEN-WIDTH 320)
(define SCREEN-HEIGHT 200)
(define HUD-HEIGHT 32)
(define VIEW-HEIGHT (- SCREEN-HEIGHT HUD-HEIGHT))
(define HALF-WIDTH (/ SCREEN-WIDTH 2.0))
(define HALF-HEIGHT (/ VIEW-HEIGHT 2.0))
(define FOV (* (/ 90.0 180.0) pi))
(define HALF-FOV (/ FOV 2.0))
(define DIST-PROJ (/ HALF-WIDTH (tan HALF-FOV)))

(define (read-palette w filepath)
  (define pal-bytes (get-lump-bytes w "PLAYPAL" filepath))
  (if (>= (bytes-length pal-bytes) 768)
      (for/vector ([i (in-range 256)])
        (let ([r (bytes-ref pal-bytes (* i 3))]
              [g (bytes-ref pal-bytes (+ (* i 3) 1))]
              [b (bytes-ref pal-bytes (+ (* i 3) 2))])
          (bytes 255 r g b)))
      (for/vector ([i (in-range 256)])
        (bytes 255 i i i))))

(struct render-engine (screen-bytes bitmap upper-clip lower-clip column-drawn colormaps palette) #:mutable)

(define (create-render-engine w filepath)
  (define screen-bytes (make-bytes (* SCREEN-WIDTH SCREEN-HEIGHT 4) 255))
  (define bitmap (make-object bitmap% SCREEN-WIDTH SCREEN-HEIGHT #f #t))
  (define upper-clip (make-vector SCREEN-WIDTH 0))
  (define lower-clip (make-vector SCREEN-WIDTH (- VIEW-HEIGHT 1)))
  (define column-drawn (make-vector SCREEN-WIDTH #f))
  (define colormaps (read-colormaps w filepath))
  (define palette (read-palette w filepath))
  (render-engine screen-bytes bitmap upper-clip lower-clip column-drawn colormaps palette))

(define (reset-render-engine! re)
  (for ([x (in-range SCREEN-WIDTH)])
    (vector-set! (render-engine-upper-clip re) x 0)
    (vector-set! (render-engine-lower-clip re) x (- VIEW-HEIGHT 1))
    (vector-set! (render-engine-column-drawn re) x #f))
  (define sbytes (render-engine-screen-bytes re))
  (for ([i (in-range 0 (* SCREEN-WIDTH VIEW-HEIGHT 4) 4)])
    (bytes-set! sbytes i 255)
    (bytes-set! sbytes (+ i 1) 32)
    (bytes-set! sbytes (+ i 2) 32)
    (bytes-set! sbytes (+ i 3) 32)))

(define (angle-to-screen-x angle)
  (let* ([tan-a (tan angle)]
         [x (- HALF-WIDTH (* tan-a DIST-PROJ))])
    (exact-floor x)))

(define (draw-column re x y1 y2 r g b)
  (when (and (>= x 0) (< x SCREEN-WIDTH))
    (define upper (vector-ref (render-engine-upper-clip re) x))
    (define lower (vector-ref (render-engine-lower-clip re) x))
    (define cy1 (max y1 upper))
    (define cy2 (min y2 lower))
    (when (<= cy1 cy2)
      (define sbytes (render-engine-screen-bytes re))
      (for ([y (in-range cy1 (+ cy2 1))])
        (define idx (* (+ (* y SCREEN-WIDTH) x) 4))
        (bytes-set! sbytes idx 255)
        (bytes-set! sbytes (+ idx 1) r)
        (bytes-set! sbytes (+ idx 2) g)
        (bytes-set! sbytes (+ idx 3) b)))))

(define (all-columns-drawn? re)
  (for/and ([x (in-range SCREEN-WIDTH)])
    (vector-ref (render-engine-column-drawn re) x)))

(define (render-seg re m seg-idx px py pz pangle)
  (define segs (map-data-segs m))
  (define vertexes (map-data-vertexes m))
  (define linedefs (map-data-linedefs m))
  (define sidedefs (map-data-sidedefs m))
  (define sectors (map-data-sectors m))

  (define s (vector-ref segs seg-idx))
  (define v1 (vector-ref vertexes (seg-v1 s)))
  (define v2 (vector-ref vertexes (seg-v2 s)))
  (define ld (vector-ref linedefs (seg-linedef s)))

  (define front-side-idx (if (= (seg-side s) 0) (linedef-side-front ld) (linedef-side-back ld)))
  (define back-side-idx (if (= (seg-side s) 0) (linedef-side-back ld) (linedef-side-front ld)))

  (when (not (= front-side-idx 65535))
    (define front-side (vector-ref sidedefs front-side-idx))
    (define front-sec (vector-ref sectors (sidedef-sector front-side)))

    (define back-sec
      (if (and (not (= back-side-idx 65535)) (< back-side-idx (vector-length sidedefs)))
          (let ([bs (vector-ref sidedefs back-side-idx)])
            (if (< (sidedef-sector bs) (vector-length sectors))
                (vector-ref sectors (sidedef-sector bs))
                #f))
          #f))

    (define x1 (- (vertex-x v1) px))
    (define y1 (- (vertex-y v1) py))
    (define x2 (- (vertex-x v2) px))
    (define y2 (- (vertex-y v2) py))

    (define cos-a (cos (- pangle)))
    (define sin-a (sin (- pangle)))

    (define tz1 (- (* x1 sin-a) (* y1 cos-a)))
    (define tz2 (- (* x2 sin-a) (* y2 cos-a)))

    (define tx1 (+ (* x1 cos-a) (* y1 sin-a)))
    (define tx2 (+ (* x2 cos-a) (* y2 sin-a)))

    (when (or (> tz1 1.0) (> tz2 1.0))
      (define-values (cx1 cz1 cx2 cz2)
        (cond
          [(<= tz1 1.0)
           (let* ([t (/ (- 1.0 tz1) (- tz2 tz1))]
                  [nx1 (+ tx1 (* t (- tx2 tx1)))])
             (values nx1 1.0 tx2 tz2))]
          [(<= tz2 1.0)
           (let* ([t (/ (- 1.0 tz2) (- tz1 tz2))]
                  [nx2 (+ tx2 (* t (- tx1 tx2)))])
             (values tx1 tz1 nx2 1.0))]
          [else (values tx1 tz1 tx2 tz2)]))

      (define angle1 (atan cx1 cz1))
      (define angle2 (atan cx2 cz2))

      (define sx1 (angle-to-screen-x angle1))
      (define sx2 (angle-to-screen-x angle2))

      (when (< sx1 sx2)
        (define start-x (max 0 sx1))
        (define end-x (min (- SCREEN-WIDTH 1) sx2))

        (when (<= start-x end-x)
          (define floor-h (sector-floor-height front-sec))
          (define ceil-h (sector-ceiling-height front-sec))

          (define light (min 255 (max 40 (sector-light-level front-sec))))
          (define r-val light)
          (define g-val (inexact->exact (round (* light 0.8))))
          (define b-val (inexact->exact (round (* light 0.6))))

          (define back-floor-h (if back-sec (sector-floor-height back-sec) floor-h))
          (define back-ceil-h (if back-sec (sector-ceiling-height back-sec) ceil-h))

          (for ([x (in-range start-x (+ end-x 1))])
            (define upper (vector-ref (render-engine-upper-clip re) x))
            (define lower (vector-ref (render-engine-lower-clip re) x))

            (when (<= upper lower)
              (define t (if (= sx1 sx2) 0.0 (/ (- x sx1) (exact->inexact (- sx2 sx1)))))
              (define cz (+ cz1 (* t (- cz2 cz1))))

              (when (> cz 0.1)
                (define scale (/ DIST-PROJ cz))

                (define wall-top-y (exact-floor (- HALF-HEIGHT (* (- ceil-h pz) scale))))
                (define wall-bot-y (exact-floor (- HALF-HEIGHT (* (- floor-h pz) scale))))

                (draw-column re x upper (min wall-top-y lower) 100 120 150)
                (draw-column re x (max wall-bot-y upper) lower 70 50 40)

                (if (not back-sec)
                    (begin
                      (draw-column re x wall-top-y wall-bot-y r-val g-val b-val)
                      (vector-set! (render-engine-column-drawn re) x #t)
                      (vector-set! (render-engine-upper-clip re) x (min VIEW-HEIGHT (max upper (+ wall-bot-y 1)))))

                    (begin
                      (when (< back-ceil-h ceil-h)
                        (define b-top-y (exact-floor (- HALF-HEIGHT (* (- back-ceil-h pz) scale))))
                        (draw-column re x wall-top-y b-top-y r-val g-val b-val)
                        (vector-set! (render-engine-upper-clip re) x (max upper b-top-y)))

                      (when (> back-floor-h floor-h)
                        (define b-bot-y (exact-floor (- HALF-HEIGHT (* (- back-floor-h pz) scale))))
                        (draw-column re x b-bot-y wall-bot-y r-val g-val b-val)
                        (vector-set! (render-engine-lower-clip re) x (min lower b-bot-y)))))))))))))

(define (render-hud re health armor ammo)
  (define sbytes (render-engine-screen-bytes re))
  (define start-y VIEW-HEIGHT)

  (for ([y (in-range start-y SCREEN-HEIGHT)])
    (for ([x (in-range SCREEN-WIDTH)])
      (define idx (* (+ (* y SCREEN-WIDTH) x) 4))
      (bytes-set! sbytes idx 255)
      (bytes-set! sbytes (+ idx 1) 48)
      (bytes-set! sbytes (+ idx 2) 48)
      (bytes-set! sbytes (+ idx 3) 54)))

  (for ([y (in-range (+ start-y 4) (- SCREEN-HEIGHT 4))])
    (for ([x (in-range 10 70)])
      (define idx (* (+ (* y SCREEN-WIDTH) x) 4))
      (bytes-set! sbytes (+ idx 1) 20)
      (bytes-set! sbytes (+ idx 2) 20)
      (bytes-set! sbytes (+ idx 3) 20)))

  (for ([y (in-range (+ start-y 4) (- SCREEN-HEIGHT 4))])
    (for ([x (in-range 80 140)])
      (define idx (* (+ (* y SCREEN-WIDTH) x) 4))
      (bytes-set! sbytes (+ idx 1) 160)
      (bytes-set! sbytes (+ idx 2) 20)
      (bytes-set! sbytes (+ idx 3) 20)))

  (for ([y (in-range (+ start-y 4) (- SCREEN-HEIGHT 4))])
    (for ([x (in-range 180 240)])
      (define idx (* (+ (* y SCREEN-WIDTH) x) 4))
      (bytes-set! sbytes (+ idx 1) 20)
      (bytes-set! sbytes (+ idx 2) 80)
      (bytes-set! sbytes (+ idx 3) 180))))

(define (render-scene re m px py pz pangle health armor ammo)
  (reset-render-engine! re)
  (define subsectors (map-data-subsectors m))

  (traverse-bsp m px py
                (lambda (ss-idx)
                  (if (all-columns-drawn? re)
                      'stop
                      (let* ([ss (vector-ref subsectors ss-idx)]
                             [num-segs (subsector-num-segs ss)]
                             [first-seg (subsector-first-seg ss)])
                        (for ([i (in-range num-segs)])
                          (render-seg re m (+ first-seg i) px py pz pangle))
                        #f))))

  (render-hud re health armor ammo)
  (send (render-engine-bitmap re) set-argb-pixels 0 0 SCREEN-WIDTH SCREEN-HEIGHT (render-engine-screen-bytes re)))
