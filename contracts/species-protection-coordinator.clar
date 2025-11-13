;; Species Protection Coordinator Contract
;; Manages wildlife tracking, habitat monitoring, conservation projects, and volunteer coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-exists (err u104))

;; Data Variables
(define-data-var next-species-id uint u1)
(define-data-var next-sighting-id uint u1)
(define-data-var next-project-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var system-active bool true)

;; Conservation status
(define-constant status-critically-endangered u1)
(define-constant status-endangered u2)
(define-constant status-vulnerable u3)
(define-constant status-near-threatened u4)
(define-constant status-least-concern u5)

;; Project status
(define-constant project-planning u1)
(define-constant project-active u2)
(define-constant project-completed u3)
(define-constant project-suspended u4)

;; Data Maps

;; Species registry
(define-map species
  { species-id: uint }
  {
    name: (string-ascii 100),
    scientific-name: (string-ascii 100),
    conservation-status: uint,
    population-estimate: uint,
    habitat-type: (string-ascii 100),
    tracked-count: uint,
    last-updated: uint,
    active: bool
  }
)

;; Wildlife sightings
(define-map sightings
  { sighting-id: uint }
  {
    species-id: uint,
    reporter: principal,
    location: (string-ascii 200),
    count: uint,
    verified: bool,
    photo-hash: (optional (buff 32)),
    notes: (string-ascii 500),
    timestamp: uint
  }
)

;; Conservation projects
(define-map projects
  { project-id: uint }
  {
    title: (string-ascii 200),
    coordinator: principal,
    target-species: (list 10 uint),
    location: (string-ascii 200),
    funding-goal: uint,
    funding-raised: uint,
    volunteers-needed: uint,
    volunteers-assigned: uint,
    status: uint,
    started-at: uint
  }
)

;; Volunteers
(define-map volunteers
  { volunteer-id: uint }
  {
    principal: principal,
    name: (string-ascii 100),
    specialization: (string-ascii 100),
    hours-contributed: uint,
    projects-participated: uint,
    verified: bool,
    active: bool,
    joined-at: uint
  }
)

;; Volunteer assignments
(define-map project-assignments
  { project-id: uint, volunteer-id: uint }
  {
    assigned-at: uint,
    hours-logged: uint,
    tasks-completed: uint
  }
)

;; Habitat monitoring
(define-map habitat-data
  { location: (string-ascii 200), measurement-id: uint }
  {
    recorder: principal,
    species-present: (list 10 uint),
    health-score: uint,
    threats: (string-ascii 300),
    recommendations: (string-ascii 300),
    recorded-at: uint
  }
)

;; Education programs
(define-map education-programs
  { program-id: uint }
  {
    title: (string-ascii 100),
    educator: principal,
    participants: uint,
    species-covered: (list 10 uint),
    completion-rate: uint,
    active: bool
  }
)

;; Volunteer principal mapping
(define-map volunteer-principals
  { principal: principal }
  { volunteer-id: uint }
)

;; Read-only functions

(define-read-only (get-species (species-id uint))
  (map-get? species { species-id: species-id })
)

(define-read-only (get-sighting (sighting-id uint))
  (map-get? sightings { sighting-id: sighting-id })
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-volunteer-by-principal (volunteer-principal principal))
  (match (map-get? volunteer-principals { principal: volunteer-principal })
    volunteer-data (map-get? volunteers { volunteer-id: (get volunteer-id volunteer-data) })
    none
  )
)

(define-read-only (get-assignment (project-id uint) (volunteer-id uint))
  (map-get? project-assignments { project-id: project-id, volunteer-id: volunteer-id })
)

(define-read-only (get-habitat-data (location (string-ascii 200)) (measurement-id uint))
  (map-get? habitat-data { location: location, measurement-id: measurement-id })
)

(define-read-only (is-system-active)
  (var-get system-active)
)

;; Public functions

;; Register species
(define-public (register-species
  (name (string-ascii 100))
  (scientific-name (string-ascii 100))
  (conservation-status uint)
  (population-estimate uint)
  (habitat-type (string-ascii 100))
)
  (let
    (
      (species-id (var-get next-species-id))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set species
      { species-id: species-id }
      {
        name: name,
        scientific-name: scientific-name,
        conservation-status: conservation-status,
        population-estimate: population-estimate,
        habitat-type: habitat-type,
        tracked-count: u0,
        last-updated: stacks-block-height,
        active: true
      }
    )
    (var-set next-species-id (+ species-id u1))
    (ok species-id)
  )
)

;; Report sighting
(define-public (report-sighting
  (species-id uint)
  (location (string-ascii 200))
  (count uint)
  (photo-hash (optional (buff 32)))
  (sighting-notes (string-ascii 500))
)
  (let
    (
      (sighting-id (var-get next-sighting-id))
      (target-species (unwrap! (map-get? species { species-id: species-id }) err-not-found))
    )
    (map-set sightings
      { sighting-id: sighting-id }
      {
        species-id: species-id,
        reporter: tx-sender,
        location: location,
        count: count,
        verified: false,
        photo-hash: photo-hash,
        notes: sighting-notes,
        timestamp: stacks-block-height
      }
    )
    (map-set species
      { species-id: species-id }
      (merge target-species { tracked-count: (+ (get tracked-count target-species) u1) })
    )
    (var-set next-sighting-id (+ sighting-id u1))
    (ok sighting-id)
  )
)

;; Verify sighting (admin only)
(define-public (verify-sighting (sighting-id uint))
  (let
    (
      (sighting (unwrap! (map-get? sightings { sighting-id: sighting-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set sightings
      { sighting-id: sighting-id }
      (merge sighting { verified: true })
    )
    (ok true)
  )
)

;; Create conservation project
(define-public (create-project
  (title (string-ascii 200))
  (target-species (list 10 uint))
  (location (string-ascii 200))
  (funding-goal uint)
  (volunteers-needed uint)
)
  (let
    (
      (project-id (var-get next-project-id))
    )
    (map-set projects
      { project-id: project-id }
      {
        title: title,
        coordinator: tx-sender,
        target-species: target-species,
        location: location,
        funding-goal: funding-goal,
        funding-raised: u0,
        volunteers-needed: volunteers-needed,
        volunteers-assigned: u0,
        status: project-planning,
        started-at: stacks-block-height
      }
    )
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Register volunteer
(define-public (register-volunteer
  (name (string-ascii 100))
  (specialization (string-ascii 100))
)
  (let
    (
      (volunteer-id (var-get next-volunteer-id))
    )
    (asserts! (is-none (map-get? volunteer-principals { principal: tx-sender })) err-already-exists)
    (map-set volunteers
      { volunteer-id: volunteer-id }
      {
        principal: tx-sender,
        name: name,
        specialization: specialization,
        hours-contributed: u0,
        projects-participated: u0,
        verified: false,
        active: true,
        joined-at: stacks-block-height
      }
    )
    (map-set volunteer-principals { principal: tx-sender } { volunteer-id: volunteer-id })
    (var-set next-volunteer-id (+ volunteer-id u1))
    (ok volunteer-id)
  )
)

;; Assign volunteer to project
(define-public (assign-volunteer (project-id uint) (volunteer-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get coordinator project)) err-unauthorized)
    (asserts! (get verified volunteer) err-unauthorized)
    (asserts! (< (get volunteers-assigned project) (get volunteers-needed project)) err-invalid-status)
    
    (map-set project-assignments
      { project-id: project-id, volunteer-id: volunteer-id }
      {
        assigned-at: stacks-block-height,
        hours-logged: u0,
        tasks-completed: u0
      }
    )
    
    (map-set projects
      { project-id: project-id }
      (merge project { volunteers-assigned: (+ (get volunteers-assigned project) u1) })
    )
    
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer { projects-participated: (+ (get projects-participated volunteer) u1) })
    )
    
    (ok true)
  )
)

;; Log volunteer hours
(define-public (log-volunteer-hours (project-id uint) (volunteer-id uint) (hours uint))
  (let
    (
      (assignment (unwrap! (map-get? project-assignments { project-id: project-id, volunteer-id: volunteer-id }) err-not-found))
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get principal volunteer)) err-unauthorized)
    
    (map-set project-assignments
      { project-id: project-id, volunteer-id: volunteer-id }
      (merge assignment { hours-logged: (+ (get hours-logged assignment) hours) })
    )
    
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer { hours-contributed: (+ (get hours-contributed volunteer) hours) })
    )
    
    (ok true)
  )
)

;; Record habitat assessment
(define-public (record-habitat-assessment
  (location (string-ascii 200))
  (measurement-id uint)
  (species-present (list 10 uint))
  (health-score uint)
  (threats (string-ascii 300))
  (recommendations (string-ascii 300))
)
  (begin
    (map-set habitat-data
      { location: location, measurement-id: measurement-id }
      {
        recorder: tx-sender,
        species-present: species-present,
        health-score: health-score,
        threats: threats,
        recommendations: recommendations,
        recorded-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Contribute to project funding
(define-public (contribute-funding (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (map-set projects
      { project-id: project-id }
      (merge project { funding-raised: (+ (get funding-raised project) amount) })
    )
    (ok true)
  )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get coordinator project)) err-unauthorized)
    (map-set projects
      { project-id: project-id }
      (merge project { status: new-status })
    )
    (ok true)
  )
)

;; Verify volunteer (admin only)
(define-public (verify-volunteer (volunteer-id uint))
  (let
    (
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer { verified: true })
    )
    (ok true)
  )
)

;; Update species population
(define-public (update-species-population (species-id uint) (new-estimate uint))
  (let
    (
      (target-species (unwrap! (map-get? species { species-id: species-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set species
      { species-id: species-id }
      (merge target-species {
        population-estimate: new-estimate,
        last-updated: stacks-block-height
      })
    )
    (ok true)
  )
)

;; Toggle system status
(define-public (toggle-system-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set system-active (not (var-get system-active)))
    (ok (var-get system-active))
  )
)
