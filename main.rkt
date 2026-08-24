#lang racket/gui

(require "wad.rkt" "bsp.rkt" "render.rkt")

(define wad-path (make-parameter "/tmp/freedoom-0.13.0/freedoom1.wad"))
(define map-name (make-parameter "E1M1"))

(command-line
 #:program "racket-doom"
 #:once-each
 [("-w" "--wad") w-path "Path to WAD file" (wad-path w-path)]
 [("-m" "--map") m-name "Map name (e.g. E1M1, MAP01)" (map-name (string-upcase m-name))])

(printf "Loading WAD: ~a ...\n" (wad-path))
(define wad-obj (read-wad (wad-path)))
(printf "Loading Map: ~a ...\n" (map-name))
(define map-obj (read-map-data wad-obj (map-name) (wad-path)))

(define-values (start-x start-y start-angle) (find-player-start map-obj))

(struct player-state
  (x y z angle eye-height speed turn-speed keys) #:mutable)

(define keys-down (make-hash))

(define p-state
  (player-state start-x start-y 0.0 start-angle 41.0 8.0 0.06 keys-down))

(define (get-sector-at-point m px py)
  (define found-sector #f)
  (define subsectors (map-data-subsectors m))
  (traverse-bsp m px py
                (lambda (ss-idx)
                  (when (not found-sector)
                    (define ss (vector-ref subsectors ss-idx))
                    (define num-segs (subsector-num-segs ss))
                    (define first-seg (subsector-first-seg ss))
                    (when (> num-segs 0)
                      (define segs (map-data-segs m))
                      (define s (vector-ref segs first-seg))
                      (define linedefs (map-data-linedefs m))
                      (define ld (vector-ref linedefs (seg-linedef s)))
                      (define sidedefs (map-data-sidedefs m))
                      (define side-idx (if (= (seg-side s) 0) (linedef-side-front ld) (linedef-side-back ld)))
                      (when (not (= side-idx 65535))
                        (define sd (vector-ref sidedefs side-idx))
                        (define sectors (map-data-sectors m))
                        (set! found-sector (vector-ref sectors (sidedef-sector sd))))))
                  'stop))
  found-sector)

(define (update-player!)
  (define keys (player-state-keys p-state))

  (when (or (hash-ref keys 'left #f) (hash-ref keys #\a #f))
    (set-player-state-angle! p-state (+ (player-state-angle p-state) (player-state-turn-speed p-state))))
  (when (or (hash-ref keys 'right #f) (hash-ref keys #\d #f))
    (set-player-state-angle! p-state (- (player-state-angle p-state) (player-state-turn-speed p-state))))

  (define move-dir 0)
  (when (or (hash-ref keys 'up #f) (hash-ref keys #\w #f))
    (set! move-dir (+ move-dir 1)))
  (when (or (hash-ref keys 'down #f) (hash-ref keys #\s #f))
    (set! move-dir (- move-dir 1)))

  (when (not (= move-dir 0))
    (define spd (* move-dir (player-state-speed p-state)))
    (define angle (player-state-angle p-state))
    (define dx (* spd (cos angle)))
    (define dy (* spd (sin angle)))

    (define new-x (+ (player-state-x p-state) dx))
    (define new-y (+ (player-state-y p-state) dy))

    (define sec (get-sector-at-point map-obj new-x new-y))
    (if sec
        (begin
          (set-player-state-x! p-state new-x)
          (set-player-state-y! p-state new-y)
          (set-player-state-z! p-state (+ (sector-floor-height sec) (player-state-eye-height p-state))))
        (begin
          (set-player-state-x! p-state new-x)
          (set-player-state-y! p-state new-y)))))

(define re (create-render-engine))

(define frame (new frame%
                   [label "Knee-Deep-in-the-RACKET (DOOM Engine)"]
                   [width (* SCREEN-WIDTH 3)]
                   [height (* SCREEN-HEIGHT 3)]))

(define doom-canvas%
  (class canvas%
    (define/override (on-char event)
      (define key (send event get-key-code))
      (define key-type (send event get-key-release-code))
      (cond
        [(eq? key 'release)
         (hash-set! keys-down key-type #f)]
        [else
         (hash-set! keys-down key #t)]))
    (super-new)))

(define canvas
  (new doom-canvas%
       [parent frame]
       [paint-callback
        (lambda (c dc)
          (update-player!)
          (render-scene re map-obj
                        (player-state-x p-state)
                        (player-state-y p-state)
                        (player-state-z p-state)
                        (player-state-angle p-state))
          (send dc set-scale 3.0 3.0)
          (send dc draw-bitmap (render-engine-bitmap re) 0 0))]))

(define timer
  (new timer%
       [notify-callback (lambda () (send canvas refresh))]
       [interval 33]))

(send frame show #t)
(printf "DOOM Engine Started! WASD / Arrow keys to move and look around.\n")
