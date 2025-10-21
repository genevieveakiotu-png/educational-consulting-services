;; Educational Consultant Platform Contract
;; School improvement planning, instructional coaching, leadership development, and outcome tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-data (err u102))
(define-constant err-already-exists (err u103))

;; Data Variables
(define-data-var next-consultant-id uint u1)
(define-data-var next-school-id uint u1)
(define-data-var next-project-id uint u1)

;; Data Maps
(define-map certified-consultants {consultant-id: uint} {
  principal-id: principal,
  consultant-name: (string-ascii 50),
  specialization: (string-ascii 50),
  experience-years: uint,
  certification-level: uint,
  active-projects: uint,
  success-rate: uint,
  registered-at: uint
})
(define-map school-profiles {school-id: uint} {
  school-name: (string-ascii 100),
  district: (string-ascii 50),
  student-enrollment: uint,
  performance-grade: uint,
  improvement-areas: (list 5 (string-ascii 30)),
  contact-principal: principal,
  registered-at: uint
})
(define-map consulting-projects {project-id: uint} {
  consultant-id: uint,
  school-id: uint,
  project-type: (string-ascii 50),
  objectives: (string-ascii 300),
  start-date: uint,
  target-completion: uint,
  status: (string-ascii 20),
  budget-allocated: uint,
  current-phase: (string-ascii 50)
})
(define-map outcome-tracking {project-id: uint} {
  baseline-metrics: (string-ascii 200),
  current-metrics: (string-ascii 200),
  improvement-percentage: uint,
  milestones-completed: uint,
  total-milestones: uint,
  last-updated: uint
})
(define-map leadership-assessments {school-id: uint} {
  assessment-date: uint,
  leadership-score: uint,
  areas-strength: (list 3 (string-ascii 30)),
  areas-improvement: (list 3 (string-ascii 30)),
  consultant-notes: (string-ascii 200),
  next-review: uint
})

;; Read-only functions
(define-read-only (get-consultant (consultant-id uint))
  (map-get? certified-consultants {consultant-id: consultant-id})
)

(define-read-only (get-school-profile (school-id uint))
  (map-get? school-profiles {school-id: school-id})
)

(define-read-only (get-project (project-id uint))
  (map-get? consulting-projects {project-id: project-id})
)

(define-read-only (get-project-outcomes (project-id uint))
  (map-get? outcome-tracking {project-id: project-id})
)

(define-read-only (get-leadership-assessment (school-id uint))
  (map-get? leadership-assessments {school-id: school-id})
)

;; Private functions
(define-private (is-authorized-consultant (consultant-id uint))
  (match (get-consultant consultant-id)
    consultant (is-eq tx-sender (get principal-id consultant))
    false
  )
)

(define-private (calculate-success-rate (completed-projects uint) (successful-projects uint))
  (if (> completed-projects u0)
    (/ (* successful-projects u100) completed-projects)
    u0
  )
)

;; Public functions
(define-public (register-consultant (consultant-name (string-ascii 50)) (specialization (string-ascii 50)) 
                                   (experience-years uint) (certification-level uint))
  (let ((consultant-id (var-get next-consultant-id)))
    (asserts! (> (len consultant-name) u0) err-invalid-data)
    (asserts! (<= certification-level u5) err-invalid-data)
    (map-set certified-consultants
             {consultant-id: consultant-id}
             {principal-id: tx-sender, consultant-name: consultant-name, specialization: specialization,
              experience-years: experience-years, certification-level: certification-level,
              active-projects: u0, success-rate: u0, registered-at: stacks-block-height})
    (var-set next-consultant-id (+ consultant-id u1))
    (ok consultant-id)
  )
)

(define-public (register-school (school-name (string-ascii 100)) (district (string-ascii 50)) 
                               (student-enrollment uint) (performance-grade uint) 
                               (improvement-areas (list 5 (string-ascii 30))))
  (let ((school-id (var-get next-school-id)))
    (asserts! (> (len school-name) u0) err-invalid-data)
    (asserts! (<= performance-grade u5) err-invalid-data)
    (map-set school-profiles
             {school-id: school-id}
             {school-name: school-name, district: district, student-enrollment: student-enrollment,
              performance-grade: performance-grade, improvement-areas: improvement-areas,
              contact-principal: tx-sender, registered-at: stacks-block-height})
    (var-set next-school-id (+ school-id u1))
    (ok school-id)
  )
)

(define-public (create-consulting-project (consultant-id uint) (school-id uint) (project-type (string-ascii 50))
                                         (objectives (string-ascii 300)) (target-completion uint) (budget-allocated uint))
  (let ((project-id (var-get next-project-id))
        (consultant (unwrap! (get-consultant consultant-id) err-not-found))
        (school (unwrap! (get-school-profile school-id) err-not-found)))
    (asserts! (is-authorized-consultant consultant-id) err-not-authorized)
    (asserts! (> (len project-type) u0) err-invalid-data)
    (map-set consulting-projects
             {project-id: project-id}
             {consultant-id: consultant-id, school-id: school-id, project-type: project-type,
              objectives: objectives, start-date: stacks-block-height, target-completion: target-completion,
              status: "active", budget-allocated: budget-allocated, current-phase: "planning"})
    (map-set certified-consultants
             {consultant-id: consultant-id}
             (merge consultant {active-projects: (+ (get active-projects consultant) u1)}))
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

(define-public (update-project-outcomes (project-id uint) (baseline-metrics (string-ascii 200))
                                       (current-metrics (string-ascii 200)) (improvement-percentage uint)
                                       (milestones-completed uint) (total-milestones uint))
  (let ((project (unwrap! (get-project project-id) err-not-found)))
    (asserts! (is-authorized-consultant (get consultant-id project)) err-not-authorized)
    (asserts! (<= milestones-completed total-milestones) err-invalid-data)
    (map-set outcome-tracking
             {project-id: project-id}
             {baseline-metrics: baseline-metrics, current-metrics: current-metrics,
              improvement-percentage: improvement-percentage, milestones-completed: milestones-completed,
              total-milestones: total-milestones, last-updated: stacks-block-height})
    (ok true)
  )
)

(define-public (conduct-leadership-assessment (school-id uint) (leadership-score uint)
                                             (areas-strength (list 3 (string-ascii 30)))
                                             (areas-improvement (list 3 (string-ascii 30)))
                                             (consultant-notes (string-ascii 200)) (next-review uint))
  (let ((school (unwrap! (get-school-profile school-id) err-not-found)))
    (asserts! (<= leadership-score u100) err-invalid-data)
    (map-set leadership-assessments
             {school-id: school-id}
             {assessment-date: stacks-block-height, leadership-score: leadership-score,
              areas-strength: areas-strength, areas-improvement: areas-improvement,
              consultant-notes: consultant-notes, next-review: next-review})
    (ok true)
  )
)

(define-public (complete-project (project-id uint) (successful bool))
  (let ((project (unwrap! (get-project project-id) err-not-found))
        (consultant (unwrap! (get-consultant (get consultant-id project)) err-not-found)))
    (asserts! (is-authorized-consultant (get consultant-id project)) err-not-authorized)
    (asserts! (is-eq (get status project) "active") err-invalid-data)
    (map-set consulting-projects
             {project-id: project-id}
             (merge project {status: (if successful "completed" "failed"), current-phase: "completed"}))
    (map-set certified-consultants
             {consultant-id: (get consultant-id project)}
             (merge consultant {active-projects: (- (get active-projects consultant) u1)}))
    (ok true)
  )
)

(define-public (update-project-phase (project-id uint) (new-phase (string-ascii 50)))
  (let ((project (unwrap! (get-project project-id) err-not-found)))
    (asserts! (is-authorized-consultant (get consultant-id project)) err-not-authorized)
    (asserts! (> (len new-phase) u0) err-invalid-data)
    (map-set consulting-projects
             {project-id: project-id}
             (merge project {current-phase: new-phase}))
    (ok true)
  )
)

