;;;; src/text/digests.lisp --- SHA-256 and SHA3-256 of a few octets, for the checks in addresses.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.text)

(defparameter *sha256-constants*
  (coerce '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
            #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
            #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
            #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
            #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
            #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
            #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
            #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
          '(simple-array (unsigned-byte 32) (64)))
  "SHA-256's round constants (FIPS 180-4).")

(defun short-sha256 (octets end digest)
  "The SHA-256 digest (FIPS 180-4) of the first END of OCTETS, a short
message of at most 55 octets, which one block holds, written into DIGEST, 32
octets, which it returns: for the few octets a check sums, as a Bitcoin
address's. DIGEST may be OCTETS."
  (declare (optimize speed) (type (simple-array (unsigned-byte 8) (*)) octets digest) (type (integer 0 55) end))
  (let ((k *sha256-constants*))
    (declare (type (simple-array (unsigned-byte 32) (64)) k))
    (with-scratch-vectors ((h 8 :element-type (unsigned-byte 32))
                           (message 64 :initial-element 0)
                           (w 64 :element-type (unsigned-byte 32)))
      (declare (type (simple-array (unsigned-byte 32) (64)) w)
               (type (simple-array (unsigned-byte 32) (8)) h)
               (type (simple-array (unsigned-byte 8) (64)) message))
      (setf (aref h 0) #x6a09e667 (aref h 1) #xbb67ae85 (aref h 2) #x3c6ef372 (aref h 3) #xa54ff53a
            (aref h 4) #x510e527f (aref h 5) #x9b05688c (aref h 6) #x1f83d9ab (aref h 7) #x5be0cd19)
      ;; the one block: the message, a one bit, and its length in bits at the end
      (replace message octets :end2 end)
      (setf (aref message end) #x80)
      (loop for i from 0 below 8
            do (setf (aref message (- 63 i)) (ldb (byte 8 (* 8 i)) (* 8 end))))
      (macrolet ((rotr (x n) `(logior (ash ,x (- ,n)) (ldb (byte 32 0) (ash ,x (- 32 ,n)))))
                 (add (&rest xs) `(ldb (byte 32 0) (+ ,@xs))))
        (dotimes (i 16)
          (setf (aref w i) (logior (ash (aref message (* 4 i)) 24) (ash (aref message (+ (* 4 i) 1)) 16)
                                   (ash (aref message (+ (* 4 i) 2)) 8) (aref message (+ (* 4 i) 3)))))
        (loop for i from 16 below 64
              do (let ((a (aref w (- i 15))) (b (aref w (- i 2))))
                   (setf (aref w i)
                         (add (aref w (- i 16)) (logxor (rotr a 7) (rotr a 18) (ash a -3))
                              (aref w (- i 7)) (logxor (rotr b 17) (rotr b 19) (ash b -10))))))
        (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
              (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
          (declare (type (unsigned-byte 32) a b c d e f g hh))
          (dotimes (i 64)
            (let* ((t1 (add hh (logxor (rotr e 6) (rotr e 11) (rotr e 25))
                            (logxor (logand e f) (logand (logxor e #xffffffff) g))
                            (aref k i) (aref w i)))
                   (t2 (add (logxor (rotr a 2) (rotr a 13) (rotr a 22))
                            (logxor (logand a b) (logand a c) (logand b c)))))
              (setf hh g g f f e e (add d t1) d c c b b a a (add t1 t2))))
          (setf (aref h 0) (add (aref h 0) a) (aref h 1) (add (aref h 1) b)
                (aref h 2) (add (aref h 2) c) (aref h 3) (add (aref h 3) d)
                (aref h 4) (add (aref h 4) e) (aref h 5) (add (aref h 5) f)
                (aref h 6) (add (aref h 6) g) (aref h 7) (add (aref h 7) hh))))
      (dotimes (i 8 digest)
        (dotimes (j 4)
          (setf (aref digest (+ (* 4 i) j)) (ldb (byte 8 (* 8 (- 3 j))) (aref h i))))))))

(defparameter *keccak-round-constants*
  (coerce '(#x0000000000000001 #x0000000000008082 #x800000000000808A #x8000000080008000
            #x000000000000808B #x0000000080000001 #x8000000080008081 #x8000000000008009
            #x000000000000008A #x0000000000000088 #x0000000080008009 #x000000008000000A
            #x000000008000808B #x800000000000008B #x8000000000008089 #x8000000000008003
            #x8000000000008002 #x8000000000000080 #x000000000000800A #x800000008000000A
            #x8000000080008081 #x8000000000008080 #x0000000080000001 #x8000000080008008)
          '(simple-array (unsigned-byte 64) (24)))
  "Keccak-f[1600]'s round constants (FIPS 202).")

(defparameter *keccak-rotations*
  (coerce '(0 1 62 28 27 36 44 6 55 20 3 10 43 25 39 41 45 15 21 8 18 2 61 56 14)
          '(simple-array (unsigned-byte 8) (25)))
  "How far Keccak-f[1600] turns each lane, lane X + 5Y (FIPS 202).")

(defun sha3-256 (octets &optional (end (length octets))
                           (digest (make-array 32 :element-type '(unsigned-byte 8))))
  "The SHA3-256 digest (FIPS 202) of the first END of OCTETS, all of them when
not given, a short message of at most 1000 octets, written into DIGEST, 32
octets, a new one when not given, which it returns: for the few octets a check
sums, as an onion address's."
  (declare (optimize speed) (type (simple-array (unsigned-byte 8) (*)) octets digest) (type (integer 0 1000) end))
  (let* ((size (* 136 (ceiling (1+ end) 136)))
         (round-constants *keccak-round-constants*)
         (rotations *keccak-rotations*))
    (declare (type (simple-array (unsigned-byte 64) (24)) round-constants)
             (type (simple-array (unsigned-byte 8) (25)) rotations)
             (type fixnum size))
    (with-scratch-vectors ((a 25 :element-type (unsigned-byte 64) :initial-element 0)
                           (b 25 :element-type (unsigned-byte 64) :initial-element 0)
                           (c 5 :element-type (unsigned-byte 64) :initial-element 0)
                           (padded size :initial-element 0))
      (declare (type (simple-array (unsigned-byte 64) (25)) a b)
               (type (simple-array (unsigned-byte 64) (5)) c)
               (type (simple-array (unsigned-byte 8) (*)) padded))
      (flet ((rot (x n)
               (declare (type (unsigned-byte 64) x) (type (integer 0 63) n))
               (logior (ldb (byte 64 0) (ash x n)) (ash x (- n 64)))))
        (declare (inline rot))
        (replace padded octets :end2 end)
        (setf (aref padded end) #x06)
        (setf (aref padded (1- size)) (logior (aref padded (1- size)) #x80))
        (loop for block of-type fixnum from 0 below size by 136
              do (dotimes (lane 17)
                   (dotimes (k 8)
                     (setf (aref a lane) (logxor (aref a lane) (ash (aref padded (+ block (* 8 lane) k)) (* 8 k))))))
                 (dotimes (round 24)
                   (dotimes (x 5)
                     (setf (aref c x)
                           (logxor (aref a x) (aref a (+ x 5)) (aref a (+ x 10)) (aref a (+ x 15)) (aref a (+ x 20)))))
                   (dotimes (x 5)
                     (let ((d (logxor (aref c (mod (+ x 4) 5)) (rot (aref c (mod (1+ x) 5)) 1))))
                       (dotimes (y 5) (setf (aref a (+ x (* 5 y))) (logxor (aref a (+ x (* 5 y))) d)))))
                   (dotimes (x 5)
                     (dotimes (y 5)
                       (setf (aref b (+ y (* 5 (mod (+ (* 2 x) (* 3 y)) 5))))
                             (rot (aref a (+ x (* 5 y))) (aref rotations (+ x (* 5 y)))))))
                   (dotimes (x 5)
                     (dotimes (y 5)
                       (setf (aref a (+ x (* 5 y)))
                             (logxor (aref b (+ x (* 5 y)))
                                     (logand (logxor (aref b (+ (mod (1+ x) 5) (* 5 y))) #xFFFFFFFFFFFFFFFF)
                                             (aref b (+ (mod (+ x 2) 5) (* 5 y))))))))
                   (setf (aref a 0) (logxor (aref a 0) (aref round-constants round))))))
      (dotimes (i 32 digest)
        (setf (aref digest i) (ldb (byte 8 (* 8 (mod i 8))) (aref a (floor i 8))))))))
