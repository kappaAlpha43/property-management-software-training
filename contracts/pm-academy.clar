
(define-constant academy-admin tx-sender)
(define-constant course-completion-fee u1500)
(define-constant min-passing-score u75)
(define-constant max-students-per-course u200)

(define-data-var total-courses uint u0)
(define-data-var total-instructors uint u0)
(define-data-var certificates-issued uint u0)
(define-data-var total-students uint u0)

(define-map instructor-registry principal { certified: bool, specialization: (string-ascii 64), courses-taught: uint })
(define-map student-profiles principal { enrolled: bool, courses-completed: uint, avg-score: uint })
(define-map courses { course-id: uint } { name: (string-ascii 100), instructor: principal, difficulty: uint, enrollment-count: uint })
(define-map course-enrollment { course-id: uint, student: principal } { status: (string-ascii 32), score: uint, completion-date: uint })
(define-map certifications { student: principal, course-id: uint } { issued: bool, issue-date: uint })
(define-map troubleshooting-guides { guide-id: uint } { topic: (string-ascii 64), solution-content: (string-ascii 256) })

(define-public (register-instructor (specialization (string-ascii 64)))
  (begin
    (asserts! (is-none (map-get? instructor-registry tx-sender)) (err u1))
    (map-set instructor-registry tx-sender { certified: false, specialization: specialization, courses-taught: u0 })
    (ok true)))

(define-public (certify-instructor (instructor principal))
  (begin
    (asserts! (is-eq tx-sender academy-admin) (err u2))
    (match (map-get? instructor-registry instructor)
      instructor-data
        (begin
          (map-set instructor-registry instructor (merge instructor-data { certified: true }))
          (var-set total-instructors (+ (var-get total-instructors) u1))
          (ok true))
      (err u3))))

(define-public (enroll-student)
  (begin
    (asserts! (is-none (map-get? student-profiles tx-sender)) (err u4))
    (map-set student-profiles tx-sender { enrolled: true, courses-completed: u0, avg-score: u0 })
    (var-set total-students (+ (var-get total-students) u1))
    (ok true)))

(define-public (create-course (course-id uint) (name (string-ascii 100)) (difficulty uint))
  (begin
    (asserts! (is-eq tx-sender academy-admin) (err u5))
    (asserts! (<= difficulty u10) (err u6))
    (map-set courses { course-id: course-id } { name: name, instructor: tx-sender, difficulty: difficulty, enrollment-count: u0 })
    (var-set total-courses (+ (var-get total-courses) u1))
    (ok course-id)))

(define-public (enroll-in-course (course-id uint))
  (begin
    (asserts! (is-some (map-get? student-profiles tx-sender)) (err u7))
    (match (map-get? courses { course-id: course-id })
      course-data
        (if (< (get enrollment-count course-data) max-students-per-course)
          (begin
            (map-set course-enrollment { course-id: course-id, student: tx-sender } { status: "active", score: u0, completion-date: u0 })
            (map-set courses { course-id: course-id } (merge course-data { enrollment-count: (+ (get enrollment-count course-data) u1) }))
            (ok true))
          (err u8))
      (err u9))))

(define-public (complete-course (course-id uint) (final-score uint))
  (begin
    (asserts! (>= final-score min-passing-score) (err u10))
    (match (map-get? course-enrollment { course-id: course-id, student: tx-sender })
      enrollment
        (begin
          (map-set course-enrollment { course-id: course-id, student: tx-sender } (merge enrollment { status: "completed", score: final-score }))
          (if (>= final-score min-passing-score)
            (begin
              (map-set certifications { student: tx-sender, course-id: course-id } { issued: true, issue-date: u0 })
              (var-set certificates-issued (+ (var-get certificates-issued) u1))
              (ok true))
            (err u11)))
      (err u12))))

(define-public (add-troubleshooting-guide (guide-id uint) (topic (string-ascii 64)) (solution (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender academy-admin) (err u13))
    (map-set troubleshooting-guides { guide-id: guide-id } { topic: topic, solution-content: solution })
    (ok true)))

(define-read-only (get-instructor-profile (instructor principal))
  (map-get? instructor-registry instructor))

(define-read-only (get-student-profile (student principal))
  (map-get? student-profiles student))

(define-read-only (get-course-info (course-id uint))
  (map-get? courses { course-id: course-id }))

(define-read-only (get-enrollment-status (course-id uint) (student principal))
  (map-get? course-enrollment { course-id: course-id, student: student }))

(define-read-only (get-certification (student principal) (course-id uint))
  (map-get? certifications { student: student, course-id: course-id }))

(define-read-only (get-troubleshooting-guide (guide-id uint))
  (map-get? troubleshooting-guides { guide-id: guide-id }))

(define-read-only (get-academy-stats)
  { total-courses: (var-get total-courses), total-instructors: (var-get total-instructors), certificates-issued: (var-get certificates-issued), total-students: (var-get total-students) })

