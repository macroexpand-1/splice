;;;; class-shape.lisp: slot specs, capturing a live class, and a class
;;;; patch's union and final shapes. Fixtures are in fixtures.lisp.

(in-package #:splice-tests)

(def-suite class-shape :in splice-tests)
(in-suite class-shape)

;;; ---------------------------------------------------------------------
;;; Slot specs

(test a-bare-symbol-is-a-slot-with-defaults
  (is (equal '(:name x :initform nil :initfunction nil :initargs () :readers ()
               :writers () :type t :allocation :instance :documentation nil)
             (splice::canonicalize-slot-spec 'x))))

(test every-option-lands-in-the-canonical-plist
  (let ((spec (splice::canonicalize-slot-spec
               '(x :initform (+ 1 2) :initarg :x :initarg :ex
                 :accessor x-of :type integer))))
    (is (eq 'x (getf spec :name)))
    (is (equal '(+ 1 2) (getf spec :initform)))
    (is (= 3 (funcall (getf spec :initfunction))))
    (is (equal '(:x :ex) (getf spec :initargs)))
    (is (equal '(x-of) (getf spec :readers)))
    (is (equal '((setf x-of)) (getf spec :writers)))
    (is (eq 'integer (getf spec :type)))))

(test readers-and-writers-accumulate-in-order
  (let ((spec (splice::canonicalize-slot-spec
               '(x :reader r1 :reader r2 :writer w1))))
    (is (equal '(r1 r2) (getf spec :readers)))
    (is (equal '(w1) (getf spec :writers)))))

(test documentation-and-allocation-land-in-the-canonical-plist
  (let ((spec (splice::canonicalize-slot-spec
               '(x :documentation "An x." :allocation :class))))
    (is (equal "An x." (getf spec :documentation)))
    (is (eq :class (getf spec :allocation)))))

;;; ---------------------------------------------------------------------
;;; Capturing a live class

(test capture-class-shape-reads-the-direct-slots
  (multiple-value-bind (slots supers) (splice::capture-class-shape 'shape-probe)
    (is (equal '(p q r) (names-of slots)))
    (is (equal '(shape-base) supers))
    (is (equal '(:p) (getf (spec-named 'p slots) :initargs)))
    (is (equal '(p-of) (getf (spec-named 'p slots) :readers)))
    (is (eql 5 (getf (spec-named 'q slots) :initform)))
    (is (equal '((setf q-of)) (getf (spec-named 'q slots) :writers)))))

(test capture-keeps-allocation-and-documentation
  (let ((slots (splice::capture-class-shape 'shared-probe)))
    (is (eq :class (getf (spec-named 'tally slots) :allocation)))
    (is (equal "A label." (getf (spec-named 'label slots) :documentation)))))

;;; ---------------------------------------------------------------------
;;; Union and final shapes

(test the-union-adds-new-slots-and-keeps-dropped-ones
  (let ((cp (class-patch-over-old :add '(c) :drop '(b))))
    (is (equal '(a b c) (names-of (splice::class-patch-union-slots cp))))))

(test the-final-shape-drops-slots
  (let ((cp (class-patch-over-old :add '(c) :drop '(b))))
    (is (equal '(a c) (names-of (splice::class-patch-final-slots cp))))))

(test an-added-slot-never-replaces-an-old-one
  (let* ((cp (class-patch-over-old :add '((b :initform 99) c)))
         (union (splice::class-patch-union-slots cp)))
    (is (equal '(a b c) (names-of union)))
    (is (eql 1 (getf (spec-named 'b union) :initform)))))

(test the-union-and-final-shapes-share-one-initfunction
  (let ((cp (class-patch-over-old :add '((c :initform 3)))))
    (is (eq (getf (spec-named 'c (splice::class-patch-union-slots cp)) :initfunction)
            (getf (spec-named 'c (splice::class-patch-final-slots cp)) :initfunction)))))

(test a-dropped-slot-added-back-takes-its-new-spec
  (let* ((cp (class-patch-over-old :add '((b :initform 99 :reader b-of)) :drop '(b)))
         (union (splice::class-patch-union-slots cp))
         (final (splice::class-patch-final-slots cp)))
    (is (eql 1 (getf (spec-named 'b union) :initform)))
    (is (equal '(b-of) (getf (spec-named 'b union) :readers)))
    (is (equal '(a b) (names-of final)))
    (is (eql 99 (getf (spec-named 'b final) :initform)))))
