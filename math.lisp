(in-package #:3b-openxr-test)

;; some math routines used by test code (to be moved to other package
;; or replaced by a 3d math lib at some point)

(defun matrix (a b c d
               e f g h
               i j k l
               m n o p)
  (make-array 16 :element-type 'single-float
                 :initial-contents (list a e i m b f j n c g k o d h l p)))

(defun frustum (left right top bottom near far)
  (declare (type single-float left right top bottom near far))
  ;; l,r,t,b are angles, intersect with near to get clip planes for
  ;; frustum calc
  (let* ((left (* near (tan left)))
         (right (* near (tan right)))
         (top (* near (tan top)))
         (bottom (* near (tan bottom)))
         (a (/ (+ right left) (- right left)))
         (b (/ (+ top bottom) (- top bottom)))
         (c (- (/ (+ far near) (- far near))))
         (d (- (/ (* 2 far near) (- far near))))
         (e (/ (* 2 near) (- right left)))
         (f (/ (* 2 near) (- top bottom))))
    (matrix   e 0f0    a 0f0
            0f0   f    b 0f0
            0f0 0f0    c   d
            0f0 0f0 -1f0 0f0)))

(defun quat-matrix (quat)
  (let* ((w (aref quat 3))
         (x (aref quat 0))
         (y (aref quat 1))
         (z (aref quat 2))
         (ww (* w w))
         (xx (* x x))
         (yy (* y y))
         (zz (* z z))
         (2wx (* 2 w x))
         (2wy (* 2 w y))
         (2wz (* 2 w z))
         (2xy (* 2 x y))
         (2xz (* 2 x z))
         (2yz (* 2 y z)))
    (declare (ignorable ww))
    (matrix
        (- (+ ww xx) yy zz) (- 2xy 2wz)         (+ 2wy 2xz)         0.0
        (+ 2wz 2xy)         (- (+ ww yy) xx zz) (- 2yz 2wx)         0.0
        (- 2xz 2wy)         (+ 2wx 2yz)         (- (+ ww zz) xx yy) 0.0
        0.0 0.0 0.0 1.0)
    #++(matrix
     (- 1 (* 2 (+ yy zz))) (- 2xy 2wz)           (+ 2wy 2xz)         0.0
     (+ 2wz 2xy)           (- 1 (* 2 (+ xx zz))) (- 2yz 2wx)         0.0
     (- 2xz 2wy)           (+ 2wx 2yz)           (- 1 (* 2 (+ yy xx))) 0.0
     0.0 0.0 0.0 1.0)))
