#lang racket

(provide (all-defined-out))

;; Structures for WAD contents
(struct wad (type num-lumps dir-offset lumps lump-map) #:transparent)
(struct lump-entry (name pos size) #:transparent)

;; Level Structures
(struct vertex (x y) #:transparent)
(struct linedef (v1 v2 flags special tag side-front side-back) #:transparent)
(struct sidedef (x-offset y-offset top-texture bottom-texture mid-texture sector) #:transparent)
(struct sector (floor-height ceiling-height floor-pic ceiling-pic light-level special tag) #:transparent)
(struct thing (x y angle type flags) #:transparent)
(struct subsector (num-segs first-seg) #:transparent)
(struct seg (v1 v2 angle linedef side offset) #:transparent)
(struct node (x y dx dy bbox-right bbox-left child-right child-left) #:transparent)

(struct map-data (name vertexes linedefs sidedefs sectors things subsectors segs nodes) #:transparent)

;; Picture / Patch Structure
(struct patch (width height x-offset y-offset columns) #:transparent)

;; Texture Structure
(struct map-texture (name width height patch-count patches) #:transparent)
(struct texture-patch (origin-x origin-y patch-idx) #:transparent)

;; Binary Reader Helper Functions
(define (read-int16-le port)
  (let ([b0 (read-byte port)]
        [b1 (read-byte port)])
    (if (or (eof-object? b0) (eof-object? b1))
        0
        (let ([val (+ b0 (arithmetic-shift b1 8))])
          (if (>= val 32768) (- val 65536) val)))))

(define (read-uint16-le port)
  (let ([b0 (read-byte port)]
        [b1 (read-byte port)])
    (if (or (eof-object? b0) (eof-object? b1))
        0
        (+ b0 (arithmetic-shift b1 8)))))

(define (read-int32-le port)
  (let ([b0 (read-byte port)]
        [b1 (read-byte port)]
        [b2 (read-byte port)]
        [b3 (read-byte port)])
    (if (or (eof-object? b0) (eof-object? b1) (eof-object? b2) (eof-object? b3))
        0
        (let ([val (+ b0
                      (arithmetic-shift b1 8)
                      (arithmetic-shift b2 16)
                      (arithmetic-shift b3 24))])
          (if (>= val 2147483648) (- val 4294967296) val)))))

(define (read-string-bytes port len)
  (let ([bs (read-bytes len port)])
    (if (eof-object? bs)
        ""
        (let* ([s (bytes->string/utf-8 bs #\?)]
               [idx (string-index-null s)])
          (string-upcase (substring s 0 idx))))))

(define (string-index-null s)
  (let loop ([i 0])
    (if (or (>= i (string-length s))
            (char=? (string-ref s i) #\nul))
        i
        (loop (+ i 1)))))

;; Open and Read WAD Directory
(define (read-wad filename)
  (let* ([port (open-input-file filename #:mode 'binary)]
         [wad-type (read-string-bytes port 4)]
         [num-lumps (read-int32-le port)]
         [dir-offset (read-int32-le port)])
    (file-position port dir-offset)
    (define lumps
      (for/list ([i (in-range num-lumps)])
        (let* ([pos (read-int32-le port)]
               [size (read-int32-le port)]
               [name (read-string-bytes port 8)])
          (lump-entry name pos size))))

    (define lump-map (make-hash))
    (for ([l (in-list lumps)]
          [idx (in-naturals)])
      (hash-update! lump-map (lump-entry-name l) (lambda (lst) (append lst (list idx))) '()))

    (close-input-port port)
    (wad wad-type num-lumps dir-offset lumps lump-map)))

;; Read Lump Data as Bytes
(define (get-lump-bytes w lump-or-name filepath)
  (define entry
    (cond
      [(lump-entry? lump-or-name) lump-or-name]
      [(string? lump-or-name)
       (let ([indices (hash-ref (wad-lump-map w) (string-upcase lump-or-name) #f)])
         (if (and indices (not (null? indices)))
             (list-ref (wad-lumps w) (car indices))
             #f))]
      [else #f]))
  (if entry
      (call-with-input-file filepath
        (lambda (port)
          (file-position port (lump-entry-pos entry))
          (read-bytes (lump-entry-size entry) port))
        #:mode 'binary)
      #""))

;; Parse Patch / Picture format
(define (parse-patch bs)
  (if (< (bytes-length bs) 8)
      (patch 0 0 0 0 (vector))
      (let* ([p (open-input-bytes bs)]
             [w (read-uint16-le p)]
             [h (read-uint16-le p)]
             [x-off (read-int16-le p)]
             [y-off (read-int16-le p)]
             [col-offsets (for/vector ([i (in-range w)]) (read-int32-le p))]
             [col-matrix (make-vector w #f)])
        (for ([x (in-range w)])
          (let* ([col-off (vector-ref col-offsets x)]
                 [col-bytes (make-bytes h 255)])
            (let loop ([off col-off])
              (when (and (< off (bytes-length bs)) (not (= (bytes-ref bs off) 255)))
                (let* ([top-delta (bytes-ref bs off)]
                       [count (bytes-ref bs (+ off 1))])
                  (for ([i (in-range count)])
                    (let ([py (+ top-delta i)])
                      (when (< py h)
                        (bytes-set! col-bytes py (bytes-ref bs (+ off 3 i))))))
                  (loop (+ off 4 count)))))
            (vector-set! col-matrix x col-bytes)))
        (patch w h x-off y-off col-matrix))))

;; Parse COLORMAP (34 tables of 256 bytes)
(define (read-colormaps w filepath)
  (define bs (get-lump-bytes w "COLORMAP" filepath))
  (if (>= (bytes-length bs) (* 34 256))
      (for/vector ([c (in-range 34)])
        (subbytes bs (* c 256) (* (+ c 1) 256)))
      (for/vector ([c (in-range 34)])
        (make-bytes 256))))

;; Parse Map Data
(define (read-map-data w map-name filepath)
  (define lumps (wad-lumps w))
  (define indices (hash-ref (wad-lump-map w) (string-upcase map-name) #f))
  (if (not indices)
      (error "Map not found in WAD:" map-name)
      (let* ([map-idx (car indices)]
             [get-bytes-at (lambda (offset-idx)
                             (get-lump-bytes w (list-ref lumps (+ map-idx offset-idx)) filepath))])

        (define things-bytes (get-bytes-at 1))
        (define linedefs-bytes (get-bytes-at 2))
        (define sidedefs-bytes (get-bytes-at 3))
        (define vertexes-bytes (get-bytes-at 4))
        (define segs-bytes (get-bytes-at 5))
        (define ssectors-bytes (get-bytes-at 6))
        (define nodes-bytes (get-bytes-at 7))
        (define sectors-bytes (get-bytes-at 8))

        (define vertexes
          (let ([p (open-input-bytes vertexes-bytes)])
            (for/vector ([i (in-range (/ (bytes-length vertexes-bytes) 4))])
              (vertex (read-int16-le p) (read-int16-le p)))))

        (define sectors
          (let ([p (open-input-bytes sectors-bytes)])
            (for/vector ([i (in-range (/ (bytes-length sectors-bytes) 26))])
              (sector (read-int16-le p)
                      (read-int16-le p)
                      (read-string-bytes p 8)
                      (read-string-bytes p 8)
                      (read-int16-le p)
                      (read-uint16-le p)
                      (read-uint16-le p)))))

        (define sidedefs
          (let ([p (open-input-bytes sidedefs-bytes)])
            (for/vector ([i (in-range (/ (bytes-length sidedefs-bytes) 30))])
              (sidedef (read-int16-le p)
                       (read-int16-le p)
                       (read-string-bytes p 8)
                       (read-string-bytes p 8)
                       (read-string-bytes p 8)
                       (read-uint16-le p)))))

        (define linedefs
          (let ([p (open-input-bytes linedefs-bytes)])
            (for/vector ([i (in-range (/ (bytes-length linedefs-bytes) 14))])
              (linedef (read-uint16-le p)
                       (read-uint16-le p)
                       (read-uint16-le p)
                       (read-uint16-le p)
                       (read-uint16-le p)
                       (read-uint16-le p)
                       (read-uint16-le p)))))

        (define things
          (let ([p (open-input-bytes things-bytes)])
            (for/list ([i (in-range (/ (bytes-length things-bytes) 10))])
              (thing (read-int16-le p)
                     (read-int16-le p)
                     (read-int16-le p)
                     (read-uint16-le p)
                     (read-uint16-le p)))))

        (define subsectors
          (let ([p (open-input-bytes ssectors-bytes)])
            (for/vector ([i (in-range (/ (bytes-length ssectors-bytes) 4))])
              (subsector (read-uint16-le p)
                         (read-uint16-le p)))))

        (define segs
          (let ([p (open-input-bytes segs-bytes)])
            (for/vector ([i (in-range (/ (bytes-length segs-bytes) 12))])
              (seg (read-uint16-le p)
                   (read-uint16-le p)
                   (read-int16-le p)
                   (read-uint16-le p)
                   (read-uint16-le p)
                   (read-int16-le p)))))

        (define nodes
          (let ([p (open-input-bytes nodes-bytes)])
            (for/vector ([i (in-range (/ (bytes-length nodes-bytes) 28))])
              (node (read-int16-le p)
                    (read-int16-le p)
                    (read-int16-le p)
                    (read-int16-le p)
                    (vector (read-int16-le p) (read-int16-le p) (read-int16-le p) (read-int16-le p))
                    (vector (read-int16-le p) (read-int16-le p) (read-int16-le p) (read-int16-le p))
                    (read-uint16-le p)
                    (read-uint16-le p)))))

        (map-data map-name vertexes linedefs sidedefs sectors things subsectors segs nodes))))
