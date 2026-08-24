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

;; Player & Game Entities
(struct player-state
  (x y z angle eye-height speed turn-speed health armor ammo keys) #:mutable)

(struct enemy-state
  (x y type health state angle) #:mutable) ;; state: 'idle, 'chasing, 'dead

(define keys-down (make-hash))

(define p-state
  (player-state start-x start-y 0.0 start-angle 41.0 8.0 0.06 100 50 50 keys-down))

;; Extract Monster / Enemy Things from Map Data
(define enemy-types '(3001 3002 3004 9 58 3003 3005 3006))

(define enemies
  (for/list ([t (in-list (map-data-things map-obj))]
              #:when (member (thing-type t) enemy-types))
    (enemy-state (exact->inexact (thing-x t))
                 (exact->inexact (thing-y t))
                 (thing-type t)
                 100
                 'idle
                 (* (/ (thing-angle t) 180.0) pi))))

(printf "Spawned ~a enemies from map data.\n" (length enemies))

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

;; Player Physics and Enemy AI Update Loop
(define (update-game!)
  (define keys (player-state-keys p-state))

  ;; Rotation
  (when (or (hash-ref keys 'left #f) (hash-ref keys #\a #f))
    (set-player-state-angle! p-state (+ (player-state-angle p-state) (player-state-turn-speed p-state))))
  (when (or (hash-ref keys 'right #f) (hash-ref keys #\d #f))
    (set-player-state-angle! p-state (- (player-state-angle p-state) (player-state-turn-speed p-state))))

  ;; Movement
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
          (set-player-state-y! p-state new-y))))

  ;; Shooting / Fire Weapon (SPACE bar)
  (when (hash-ref keys #\space #f)
    (hash-set! keys #\space #f) ;; Single trigger
    (when (> (player-state-ammo p-state) 0)
      (set-player-state-ammo! p-state (- (player-state-ammo p-state) 1))
      ;; Check hit against enemies in front
      (define px (player-state-x p-state))
      (define py (player-state-y p-state))
      (define pangle (player-state-angle p-state))
      (for ([e (in-list enemies)]
            #:when (not (eq? (enemy-state-state e) 'dead)))
        (define edx (- (enemy-state-x e) px))
        (define edy (- (enemy-state-y e) py))
        (define dist (sqrt (+ (* edx edx) (* edy edy))))
        (define eangle (atan edy edx))
        (define diff (abs (- pangle eangle)))
        (when (and (< dist 600) (< diff 0.3))
          (set-enemy-state-health! e (- (enemy-state-health e) 50))
          (when (<= (enemy-state-health e) 0)
            (set-enemy-state-state! e 'dead))))))

  ;; Simple Enemy AI Update (chasing player if nearby)
  (define px (player-state-x p-state))
  (define py (player-state-y p-state))
  (for ([e (in-list enemies)]
        #:when (not (eq? (enemy-state-state e) 'dead)))
    (define edx (- px (enemy-state-x e)))
    (define edy (- py (enemy-state-y e)))
    (define dist (sqrt (+ (* edx edx) (* edy edy))))
    (when (< dist 500)
      (set-enemy-state-state! e 'chasing)
      (define move-speed 2.0)
      (set-enemy-state-x! e (+ (enemy-state-x e) (* move-speed (/ edx dist))))
      (set-enemy-state-y! e (+ (enemy-state-y e) (* move-speed (/ edy dist))))
      (when (< dist 40)
        ;; Enemy attack player
        (set-player-state-health! p-state (max 0 (- (player-state-health p-state) 1)))))))

(define re (create-render-engine wad-obj (wad-path)))

(define frame (new frame%
                   [label "Knee-Deep-in-the-RACKET (DOOM Engine in Racket)"]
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
          (update-game!)
          (render-scene re map-obj
                        (player-state-x p-state)
                        (player-state-y p-state)
                        (player-state-z p-state)
                        (player-state-angle p-state)
                        (player-state-health p-state)
                        (player-state-armor p-state)
                        (player-state-ammo p-state))
          (send dc set-scale 3.0 3.0)
          (send dc draw-bitmap (render-engine-bitmap re) 0 0))]))

(define timer
  (new timer%
       [notify-callback (lambda () (send canvas refresh))]
       [interval 33]))

(send frame show #t)
(printf "DOOM Engine Started! WASD / Arrow keys to move, SPACE to shoot.\n")
