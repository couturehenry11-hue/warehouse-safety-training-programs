
;; title: safety-certifier
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-SCORE u400)

;; data vars
;;

(define-data-var next-trainee-id uint u0)
(define-data-var next-course-id uint u0)
(define-data-var next-cert-id uint u0)
(define-data-var total-certified uint u0)

;; data maps
;;

(define-map trainees
  { id: uint }
  { trainee-name: (string-ascii 256), warehouse-location: (string-ascii 128), enrollment-date: uint, status: (string-ascii 64) }
)

(define-map safety-courses
  { id: uint }
  { course-name: (string-ascii 256), topic: (string-ascii 128), duration-hours: uint, hazard-focus: (string-ascii 256) }
)

(define-map certifications
  { id: uint }
  { trainee-id: uint, course-id: uint, completion-date: uint, exam-score: uint }
)

;; public functions
;;

(define-public (enroll-trainee (name (string-ascii 256)) (location (string-ascii 128)))
  (let ((new-id (var-get next-trainee-id)))
    (begin
      (map-set trainees { id: new-id }
        { trainee-name: name, warehouse-location: location, enrollment-date: burn-block-height, status: "enrolled" }
      )
      (var-set next-trainee-id (+ new-id u1))
      (ok new-id)
    )
  )
)

(define-public (create-course (name (string-ascii 256)) (topic (string-ascii 128)) (hours uint) (hazard (string-ascii 256)))
  (let ((new-id (var-get next-course-id)))
    (begin
      (map-set safety-courses { id: new-id }
        { course-name: name, topic: topic, duration-hours: hours, hazard-focus: hazard }
      )
      (var-set next-course-id (+ new-id u1))
      (ok new-id)
    )
  )
)

(define-public (issue-certification (trainee-id uint) (course-id uint) (score uint))
  (if (> score u100)
    (err ERR-INVALID-SCORE)
    (match (map-get? trainees { id: trainee-id })
      trainee
        (match (map-get? safety-courses { id: course-id })
          course
            (let ((cert-id (var-get next-cert-id)))
              (begin
                (map-set certifications { id: cert-id }
                  { trainee-id: trainee-id, course-id: course-id, completion-date: burn-block-height, exam-score: score }
                )
                (var-set next-cert-id (+ cert-id u1))
                (var-set total-certified (+ (var-get total-certified) u1))
                (map-set trainees { id: trainee-id }
                  (merge trainee { status: "certified" })
                )
                (ok cert-id)
              )
            )
          (err ERR-NOT-FOUND)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

;; read only functions
;;

(define-read-only (get-trainee (id uint))
  (map-get? trainees { id: id })
)

(define-read-only (get-course (id uint))
  (map-get? safety-courses { id: id })
)

(define-read-only (get-certification (id uint))
  (map-get? certifications { id: id })
)

(define-read-only (get-total-certified)
  (ok (var-get total-certified))
)

(define-read-only (get-trainee-status (trainee-id uint))
  (match (map-get? trainees { id: trainee-id })
    trainee (ok (get status trainee))
    (err ERR-NOT-FOUND)
  )
)

;; private functions
;;

