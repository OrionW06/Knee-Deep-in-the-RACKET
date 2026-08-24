#lang racket

(require "wad.rkt" "bsp.rkt" "render.rkt" racket/gui)

(define (run-tests)
  (printf "=== Running Racket DOOM Engine Comprehensive Tests ===\n")
  (define wad-path "/tmp/freedoom-0.13.0/freedoom1.wad")

  (printf "[1/5] Testing WAD Parser...\n")
  (define w (read-wad wad-path))
  (printf "      Loaded WAD: type=~a, lumps=~a\n" (wad-type w) (wad-num-lumps w))
  (unless (string=? (wad-type w) "IWAD")
    (error "Expected IWAD header"))

  (printf "[2/5] Testing Colormap Table Loading...\n")
  (define cm (read-colormaps w wad-path))
  (printf "      Loaded ~a colormap tables.\n" (vector-length cm))

  (printf "[3/5] Testing Level Data Parser (E1M1)...\n")
  (define m (read-map-data w "E1M1" wad-path))
  (printf "      Map E1M1: vertexes=~a, linedefs=~a, sectors=~a, nodes=~a, things=~a\n"
          (vector-length (map-data-vertexes m))
          (vector-length (map-data-linedefs m))
          (vector-length (map-data-sectors m))
          (vector-length (map-data-nodes m))
          (length (map-data-things m)))

  (printf "[4/5] Testing Player Start & BSP Traversal...\n")
  (define-values (px py angle) (find-player-start m))
  (printf "      Player Start: x=~a, y=~a, angle=~a deg\n" px py (* (/ angle pi) 180.0))

  (define ssector-count 0)
  (traverse-bsp m px py (lambda (ss-idx) (set! ssector-count (+ ssector-count 1)) #f))
  (printf "      BSP Traversal visited ~a subsectors.\n" ssector-count)

  (printf "[5/5] Testing Renderer & Saving HUD Frame Screenshot...\n")
  (define re (create-render-engine w wad-path))
  (render-scene re m px py 41.0 angle 100 50 50)
  (define saved? (send (render-engine-bitmap re) save-file "/tmp/engine_verify.png" (string->symbol "png")))
  (if saved?
      (printf "      Frame successfully saved to /tmp/engine_verify.png!\n")
      (error "Failed to save rendered frame screenshot"))

  (printf "=== ALL TESTS PASSED SUCCESSFULLY! ===\n"))

(run-tests)
