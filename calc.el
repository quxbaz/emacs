;;; Mode settings stored by Calc on Wed Dec  9 14:05:48 2026
(setq calc-graph-default-resolution 1000)
;;; Geometry — 2D
(setq calc-gnuplot-default-device "qt")
(setq calc-display-trail nil)
(setq calc-window-height 27)
(setq calc-symbolic-mode t)
(setq calc-prefer-frac t)
(setq calc-always-load-extensions t)
;;; End of mode settings
(setq var-eq-area-of-triangle '(calcFunc-eq (var A var-A) (* (frac 1 2) (* (var b var-b) (var h var-h)))))
(setq var-eq-area-of-general-triangle '(calcFunc-eq (var A var-A) (* (frac 1 2) (* (var a var-a) (* (var b var-b) (calcFunc-sin (var C var-C)))))))
(setq var-eq-area-of-trapezoid '(calcFunc-eq (var A var-A) (* (frac 1 2) (* (var h var-h) (+ (var b1 var-b1) (var b2 var-b2))))))
(setq var-eq-area-of-circular-sector '(calcFunc-eq (var A var-A) (* (frac 1 2) (* (^ (var r var-r) (cplx 2 0)) (var a var-a)))))
(setq var-eq-sum-of-interior-polygon-angles '(calcFunc-eq (var S var-S) (* 180 (- (var n var-n) 2))))
(setq var-eq-standard-equation-of-circle '(calcFunc-eq (+ (^ (- (var x var-x) (var h var-h)) 2) (^ (- (var y var-y) (var k var-k)) 2)) (^ (var r var-r) 2)))

;;; Geometry — 3D: Sphere
(setq var-eq-surface-area-of-sphere '(calcFunc-eq (var S var-S) (* 4 (* (var pi var-pi) (^ (var r var-r) 2)))))
(setq var-eq-volume-of-sphere '(calcFunc-eq (var V var-V) (* (frac 4 3) (* (var pi var-pi) (^ (var r var-r) 3)))))

;;; Geometry — 3D: Cylinder
(setq var-eq-surface-area-of-cylinder '(calcFunc-eq (var S var-S) (+ (* (cplx 2 0) (* (var pi var-pi) (* (var r var-r) (var h var-h)))) (* (cplx 2 0) (* (var pi var-pi) (^ (var r var-r) (cplx 2 0)))))))
(setq var-eq-lateral-surface-area-of-cylinder '(calcFunc-eq (var SL var-SL) (* 2 (* (var h var-h) (* (var pi var-pi) (var r var-r))))))
(setq var-eq-volume-of-cylinder '(calcFunc-eq (var V var-V) (* (var pi var-pi) (* (^ (var r var-r) (cplx 2 0)) (var h var-h)))))

;;; Geometry — 3D: Cone
(setq var-eq-surface-area-of-cone '(calcFunc-eq (var S var-S) (+ (* (var pi var-pi) (* (var r var-r) (var s var-s))) (* (var pi var-pi) (^ (var r var-r) 2)))))
(setq var-eq-lateral-surface-area-of-cone '(calcFunc-eq (var SL var-SL) (* (var pi var-pi) (* (var r var-r) (var s var-s)))))
(setq var-eq-volume-of-cone '(calcFunc-eq (var V var-V) (* (frac 1 3) (* (var pi var-pi) (* (^ (var r var-r) 2) (var h var-h))))))

;;; Geometry — 3D: Conical Frustum
(setq var-eq-surface-area-of-conical-frustrum '(calcFunc-eq (var S var-S) (+ (+ (* (var pi var-pi) (* (var s var-s) (+ (var r1 var-r1) (var r2 var-r2)))) (* (var pi var-pi) (^ (var r1 var-r1) (cplx 2 0)))) (* (var pi var-pi) (^ (var r2 var-r2) (cplx 2 0))))))
(setq var-eq-lateral-surface-area-of-conical-frustrum '(calcFunc-eq (var SL var-SL) (* (var pi var-pi) (* (var s var-s) (+ (var r1 var-r1) (var r2 var-r2))))))
(setq var-eq-volume-of-conical-frustrum '(calcFunc-eq (var V var-V) (* (frac 1 3) (* (var pi var-pi) (* (var h var-h) (+ (+ (^ (var R var-R) (cplx 2 0)) (^ (var r var-r) (cplx 2 0))) (* (var R var-R) (var r var-r))))))))

;;; Geometry — 3D: Pyramid
(setq var-eq-surface-area-of-pyramid '(calcFunc-eq (var S var-S) (+ (* (frac 1 2) (* (var p var-p) (var s var-s))) (var B var-B))))
(setq var-eq-lateral-surface-area-of-pyramid '(calcFunc-eq (var SL var-SL) (* (frac 1 2) (* (var p var-p) (var s var-s)))))
(setq var-eq-volume-of-pyramid '(calcFunc-eq (var V var-V) (* (frac 1 3) (* (var B var-B) (var h var-h)))))

;;; Trigonometry
(setq var-eq-pythagorean-triple '(calcFunc-eq (+ (^ (var a var-a) 2) (^ (var b var-b) 2)) (^ (var c var-c) 2)))
(setq var-eq-pythagorean-trigonometric-identity '(calcFunc-eq (+ (^ (calcFunc-cos (var a var-a)) (cplx 2 0)) (^ (calcFunc-sin (var a var-a)) (cplx 2 0))) (cplx 1 0)))
(setq var-eq-law-of-sines '(calcFunc-eq (/ (var a var-a) (calcFunc-sin (var A var-A))) (/ (var b var-b) (calcFunc-sin (var B var-B))) (/ (var c var-c) (calcFunc-sin (var C var-C)))))
(setq var-eq-law-of-cosines-1 '(calcFunc-eq (^ (var c var-c) 2) (- (+ (^ (var a var-a) 2) (^ (var b var-b) 2)) (* 2 (* (var a var-a) (* (var b var-b) (calcFunc-cos (var C var-C))))))))
(setq var-eq-law-of-cosines-2 '(calcFunc-eq (calcFunc-cos (var C var-C)) (/ (- (+ (^ (var a var-a) 2) (^ (var b var-b) 2)) (^ (var c var-c) 2)) (* 2 (* (var a var-a) (var b var-b))))))

;;; Trig — Zeros and extrema
(setq var-eq-sine-roots '(calcFunc-eq (calcFunc-sin (* (var n var-n) (var pi var-pi))) (cplx 0 0)))
(setq var-eq-sine-maxima '(calcFunc-eq (calcFunc-sin (+ (* 2 (* (var n var-n) (var pi var-pi))) (/ (var pi var-pi) 2))) 1))
(setq var-eq-sine-minima '(calcFunc-eq (calcFunc-sin (- (* (cplx 2 0) (* (var n var-n) (var pi var-pi))) (/ (var pi var-pi) (cplx 2 0)))) (cplx -1 0)))
(setq var-eq-cosine-roots '(calcFunc-eq (calcFunc-cos (+ (* (var n var-n) (var pi var-pi)) (/ (var pi var-pi) 2))) 0))
(setq var-eq-cosine-maxima '(calcFunc-eq (calcFunc-cos (* 2 (* (var n var-n) (var pi var-pi)))) 1))
(setq var-eq-cosine-minima '(calcFunc-eq (calcFunc-cos (+ (* (cplx 2 0) (* (var n var-n) (var pi var-pi))) (var pi var-pi))) (cplx -1 0)))
(setq var-eq-tan-roots '(calcFunc-eq (calcFunc-tan (* (var n var-n) (var pi var-pi))) 0))
(setq var-eq-cotan-roots '(calcFunc-eq (calcFunc-cot (+ (* (var n var-n) (var pi var-pi)) (/ (var pi var-pi) 2))) 0))

;;; Trigonometry — Sinusoidal Functions
(setq var-eq-sinusoidal-period '(calcFunc-eq (var T var-T) (* (/ 1 (var B var-B)) (* 2 (var pi var-pi)))))
(setq var-eq-sinusoidal-frequency '(calcFunc-eq (var f var-f) (/ 1 (var T var-T))))

;;; Trig — Asymptotes
(setq var-eq-tan-asymptotes '(+ (* (var n var-n) (var pi var-pi)) (/ (var pi var-pi) 2)))
(setq var-eq-cotan-asymptotes '(* (var n var-n) (var pi var-pi)))
(setq var-eq-secant-asymptotes '(+ (* (var n var-n) (var pi var-pi)) (/ (var pi var-pi) 2)))
(setq var-eq-cosecant-asymptotes '(* (var n var-n) (var pi var-pi)))

;;; Algebra — Exponents
(setq var-eq-product-rule '(calcFunc-eq (* (^ (var x var-x) (var a var-a)) (^ (var x var-x) (var b var-b))) (^ (var x var-x) (+ (var a var-a) (var b var-b)))))
(setq var-eq-quotient-rule '(calcFunc-eq (/ (^ (var x var-x) (var a var-a)) (^ (var x var-x) (var b var-b))) (^ (var x var-x) (- (var a var-a) (var b var-b)))))
(setq var-eq-power-rule '(calcFunc-eq (^ (var x var-x) (* (var a var-a) (var b var-b))) (^ (^ (var x var-x) (var a var-a)) (var b var-b))))
(setq var-eq-power-of-product-rule '(calcFunc-eq (^ (* (var a var-a) (var b var-b)) (var x var-x)) (* (^ (var a var-a) (var x var-x)) (^ (var b var-b) (var x var-x)))))
(setq var-eq-power-of-quotient-rule '(calcFunc-eq (^ (/ (var a var-a) (var b var-b)) (var x var-x)) (/ (^ (var a var-a) (var x var-x)) (^ (var b var-b) (var x var-x)))))
(setq var-eq-negative-exponent-rule '(calcFunc-eq (^ (var x var-x) (neg (var n var-n))) (/ 1 (^ (var x var-x) (var n var-n)))))
(setq var-eq-reciprocal-of-negative-exponent-rule '(calcFunc-eq (/ 1 (^ (var x var-x) (neg (var n var-n)))) (^ (var x var-x) (var n var-n))))

;;; Algebra
(setq var-eq-square-of-binomial-sum '(calcFunc-eq (^ (+ (var a var-a) (var b var-b)) 2) (+ (+ (^ (var a var-a) 2) (* 2 (* (var a var-a) (var b var-b)))) (^ (var b var-b) 2))))
(setq var-eq-square-of-binomial-difference '(calcFunc-eq (^ (- (var a var-a) (var b var-b)) 2) (+ (- (^ (var a var-a) 2) (* 2 (* (var a var-a) (var b var-b)))) (^ (var b var-b) 2))))
(setq var-eq-difference-of-squares '(calcFunc-eq (- (^ (var a var-a) (cplx 2 0)) (^ (var b var-b) (cplx 2 0))) (* (+ (var a var-a) (var b var-b)) (- (var a var-a) (var b var-b)))))
(setq var-eq-factoring-a-trinomial '(calcFunc-eq (+ (+ (^ (var x var-x) (cplx 2 0)) (* (+ (var a var-a) (var b var-b)) (var x var-x))) (* (var a var-a) (var b var-b))) (* (+ (var x var-x) (var a var-a)) (+ (var x var-x) (var b var-b)))))
(setq var-eq-sum-of-cubes-identity '(calcFunc-eq (+ (^ (var a var-a) 3) (^ (var b var-b) 3)) (* (+ (var a var-a) (var b var-b)) (+ (- (^ (var a var-a) 2) (* (var a var-a) (var b var-b))) (^ (var b var-b) 2)))))
(setq var-eq-difference-of-cubes-identity '(calcFunc-eq (- (^ (var a var-a) 3) (^ (var b var-b) 3)) (* (- (var a var-a) (var b var-b)) (+ (+ (^ (var a var-a) 2) (* (var a var-a) (var b var-b))) (^ (var b var-b) 2)))))
(setq var-eq-log-change-of-base-formula '(calcFunc-eq (calcFunc-log (var x var-x) (var b var-b)) (/ (calcFunc-log (var x var-x) (var k var-k)) (calcFunc-log (var b var-b) (var k var-k)))))
(setq var-eq-standard-form-of-reciprocal-function '(calcFunc-eq (var y var-y) (+ (/ (var a var-a) (- (var x var-x) (var h var-h))) (var k var-k))))
(setq var-eq-exponential-growth '(calcFunc-eq (calcFunc-f (var x var-x)) (* (var a var-a) (^ (var b var-b) (var x var-x)))))
(setq var-eq-binomial-sign-flip-rule '(calcFunc-eq (^ (- (var k var-k) (var x var-x)) 2) (^ (- (var x var-x) (var k var-k)) 2)))

;;; Algebra — Linear equations
(setq var-eq-linear-equation-standard-form '(calcFunc-eq (+ (* (var a var-a) (var x var-x)) (* (var b var-b) (var y var-y))) (var c var-c)))
(setq var-eq-linear-equation-slope-intercept-form '(calcFunc-eq (var y var-y) (+ (* (var m var-m) (var x var-x)) (var b var-b))))
(setq var-eq-linear-equation-point-slope-form '(calcFunc-eq (- (var y var-y) (var y1 var-y1)) (* (var m var-m) (- (var x var-x) (var x1 var-x1)))))
(setq var-eq-slope-formula '(calcFunc-eq (var m var-m) (/ (- (var y2 var-y2) (var y1 var-y1)) (- (var x2 var-x2) (var x1 var-x1)))))
(setq var-eq-midpoint-formula '(calcFunc-eq (var M var-M) (vec (/ (+ (var x1 var-x1) (var x2 var-x2)) 2) (/ (+ (var y1 var-y1) (var y2 var-y2)) 2))))

;;; Algebra — Combinatorics
(setq var-eq-permutations '(calcFunc-eq (var P var-P) (/ (calcFunc-fact (var n var-n)) (calcFunc-fact (- (var n var-n) (var r var-r))))))
(setq var-eq-combinations '(calcFunc-eq (var C var-C) (/ (calcFunc-fact (var n var-n)) (* (calcFunc-fact (var r var-r)) (calcFunc-fact (- (var n var-n) (var r var-r)))))))

;;; Conic sections — Parabola
(setq var-eq-vertex-form-of-horizontal-parabola '(calcFunc-eq (var x var-x) (+ (* (var a var-a) (^ (- (var y var-y) (var k var-k)) (cplx 2 0))) (var h var-h))))
(setq var-eq-vertex-form-of-vertical-parabola '(calcFunc-eq (var y var-y) (+ (* (var a var-a) (^ (- (var x var-x) (var h var-h)) 2)) (var k var-k))))
(setq var-eq-standard-form-of-horizontal-parabola '(calcFunc-eq (^ (- (var y var-y) (var k var-k)) 2) (* 4 (* (var p var-p) (- (var x var-x) (var h var-h))))))
(setq var-eq-standard-form-of-horizontal-parabola-at-origin '(calcFunc-eq (^ (var y var-y) 2) (* 4 (* (var p var-p) (var x var-x)))))
(setq var-eq-standard-form-of-vertical-parabola '(calcFunc-eq (^ (- (var x var-x) (var h var-h)) 2) (* 4 (* (var p var-p) (- (var y var-y) (var k var-k))))))
(setq var-eq-standard-form-of-vertical-parabola-at-origin '(calcFunc-eq (^ (var x var-x) 2) (* 4 (* (var p var-p) (var y var-y)))))
(setq var-eq-focus-of-horizontal-parabola '(calcFunc-eq (var x var-x) (+ (var h var-h) (var p var-p))))(setq var-eq-axis-of-symmetry-of-parabola '(calcFunc-eq (var x var-x) (neg (/ (var b var-b) (* (cplx 2 0) (var a var-a))))))
(setq var-eq-focus-of-vertical-parabola '(calcFunc-eq (var y var-y) (+ (var k var-k) (var p var-p))))
(setq var-eq-directrix-of-horizontal-parabola '(calcFunc-eq (var x var-x) (- (var h var-h) (var p var-p))))
(setq var-eq-directrix-of-vertical-parabola '(calcFunc-eq (var y var-y) (- (var k var-k) (var p var-p))))
(setq var-eq-average-of-roots '(calcFunc-eq (var x var-x) (/ (+ (var x1 var-x1) (var x2 var-x2)) (cplx 2 0))))

;;; Finance
(setq var-eq-compound-interest '(calcFunc-eq (var A var-A) (* (var P var-P) (^ (+ (cplx 1 0) (/ (var r var-r) (var n var-n))) (* (var n var-n) (var t var-t))))))
(setq var-eq-continous-compound-interest '(calcFunc-eq (var A var-A) (* (var P var-P) (^ (var e var-e) (* (var r var-r) (var t var-t))))))
(setq var-eq-simple-compound-interest '(calcFunc-eq (var A var-A) (* (var P var-P) (^ (+ (cplx 1 0) (var r var-r)) (var t var-t)))))
