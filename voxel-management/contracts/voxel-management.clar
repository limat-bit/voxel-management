;; VoxelDAO - 3D Spatial Governance Contract

;; Community members own voxel plots in a 3D coordinate space.
;; Voting power derives from owned and maintained voxels rather than token holdings.
;; Inactive voxels decay over time, and treasury proposals are anchored to regions.

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-VOXEL-TAKEN (err u101))
(define-constant ERR-VOXEL-NOT-FOUND (err u102))
(define-constant ERR-NOT-VOXEL-OWNER (err u103))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u104))
(define-constant ERR-ALREADY-VOTED (err u105))
(define-constant ERR-PROPOSAL-CLOSED (err u106))
(define-constant ERR-INSUFFICIENT-POWER (err u107))
(define-constant ERR-INVALID-COORDS (err u108))

;; Coordinate bounds for the 3D governance space (0..99 on each axis)
(define-constant MAX-COORD u99)

;; Blocks before an unmaintained voxel begins to decay (approx 1 week at 10 min/block)
(define-constant DECAY-THRESHOLD u1008)

;; Minimum voting power to submit a proposal
(define-constant MIN-PROPOSAL-POWER u1)

;; Voting period in blocks (approx 3 days)
(define-constant VOTING-PERIOD u432)

;; Base voting power granted per voxel
(define-constant BASE-VOXEL-POWER u10)

;; Adjacency bonus per adjacent owned voxel
(define-constant ADJACENCY-BONUS u2)

;; ============================================================
;; DATA MAPS AND VARS
;; ============================================================

;; Counter for proposal IDs
(define-data-var proposal-nonce uint u0)

;; Total voxels minted
(define-data-var total-voxels uint u0)

;; Voxel data keyed by (x, y, z) coordinates
(define-map voxels
  { x: uint, y: uint, z: uint }
  {
    owner: principal,
    acquired-at: uint,     ;; block height when acquired
    last-maintained: uint, ;; block height of last maintenance action
    decayed: bool
  }
)

;; Index of voxels per owner (stores count; individual lookup via voxel map)
(define-map owner-voxel-count principal uint)

;; Proposal data
(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-ascii 64),
    description: (string-ascii 512),
    ;; Region anchor: bounding box (min/max coords)
    region-x-min: uint,
    region-x-max: uint,
    region-y-min: uint,
    region-y-max: uint,
    region-z-min: uint,
    region-z-max: uint,
    votes-for: uint,
    votes-against: uint,
    start-block: uint,
    end-block: uint,
    executed: bool
  }
)

;; Track whether a principal has voted on a given proposal
(define-map has-voted { proposal-id: uint, voter: principal } bool)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Returns true if coordinates are within the valid 3D space
(define-private (valid-coords (x uint) (y uint) (z uint))
  (and (<= x MAX-COORD) (<= y MAX-COORD) (<= z MAX-COORD))
)

;; Returns the voxel count for a principal (default 0)
(define-private (get-voxel-count (who principal))
  (default-to u0 (map-get? owner-voxel-count who))
)

;; Check if a single neighbouring voxel is owned by the same principal
(define-private (neighbour-owned? (x uint) (y uint) (z uint) (owner principal))
  (match (map-get? voxels { x: x, y: y, z: z })
    voxel (and (is-eq (get owner voxel) owner) (not (get decayed voxel)))
    false
  )
)

;; Count face-adjacent neighbours owned by the same principal.
;; We check the 6 cardinal directions, guarding against underflow on axis 0.
(define-private (count-adjacency (x uint) (y uint) (z uint) (owner principal))
  (let (
    (adj-xp (if (< x MAX-COORD) (if (neighbour-owned? (+ x u1) y z owner) u1 u0) u0))
    (adj-xm (if (> x u0) (if (neighbour-owned? (- x u1) y z owner) u1 u0) u0))
    (adj-yp (if (< y MAX-COORD) (if (neighbour-owned? x (+ y u1) z owner) u1 u0) u0))
    (adj-ym (if (> y u0) (if (neighbour-owned? x (- y u1) z owner) u1 u0) u0))
    (adj-zp (if (< z MAX-COORD) (if (neighbour-owned? x y (+ z u1) owner) u1 u0) u0))
    (adj-zm (if (> z u0) (if (neighbour-owned? x y (- z u1) owner) u1 u0) u0))
  )
    (+ adj-xp (+ adj-xm (+ adj-yp (+ adj-ym (+ adj-zp adj-zm)))))
  )
)

;; Compute voting power contributed by a single voxel
(define-private (voxel-power (x uint) (y uint) (z uint) (owner principal))
  (match (map-get? voxels { x: x, y: y, z: z })
    voxel
      (if (and (is-eq (get owner voxel) owner) (not (get decayed voxel)))
        (+ BASE-VOXEL-POWER (* ADJACENCY-BONUS (count-adjacency x y z owner)))
        u0
      )
    u0
  )
)

;; Check if a voxel is within the proposal region
(define-private (in-region?
  (x uint) (y uint) (z uint)
  (xmin uint) (xmax uint)
  (ymin uint) (ymax uint)
  (zmin uint) (zmax uint))
  (and
    (and (>= x xmin) (<= x xmax))
    (and (>= y ymin) (<= y ymax))
    (and (>= z zmin) (<= z zmax))
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS
;; ============================================================

;; Acquire an unclaimed voxel plot
(define-public (acquire-voxel (x uint) (y uint) (z uint))
  (begin
    (asserts! (valid-coords x y z) ERR-INVALID-COORDS)
    (asserts! (is-none (map-get? voxels { x: x, y: y, z: z })) ERR-VOXEL-TAKEN)
    (map-set voxels
      { x: x, y: y, z: z }
      {
        owner: tx-sender,
        acquired-at: block-height,
        last-maintained: block-height,
        decayed: false
      }
    )
    (map-set owner-voxel-count tx-sender (+ (get-voxel-count tx-sender) u1))
    (var-set total-voxels (+ (var-get total-voxels) u1))
    (ok true)
  )
)

;; Maintain a voxel to reset its decay timer and keep voting power active
(define-public (maintain-voxel (x uint) (y uint) (z uint))
  (let ((voxel (unwrap! (map-get? voxels { x: x, y: y, z: z }) ERR-VOXEL-NOT-FOUND)))
    (asserts! (is-eq (get owner voxel) tx-sender) ERR-NOT-VOXEL-OWNER)
    (map-set voxels
      { x: x, y: y, z: z }
      (merge voxel { last-maintained: block-height, decayed: false })
    )
    (ok true)
  )
)

;; Mark a voxel as decayed if its maintenance has lapsed (callable by anyone)
(define-public (decay-voxel (x uint) (y uint) (z uint))
  (let ((voxel (unwrap! (map-get? voxels { x: x, y: y, z: z }) ERR-VOXEL-NOT-FOUND)))
    (asserts!
      (>= (- block-height (get last-maintained voxel)) DECAY-THRESHOLD)
      ERR-NOT-AUTHORIZED
    )
    (map-set voxels
      { x: x, y: y, z: z }
      (merge voxel { decayed: true })
    )
    (ok true)
  )
)

;; Transfer ownership of a voxel to another principal
(define-public (transfer-voxel (x uint) (y uint) (z uint) (recipient principal))
  (let ((voxel (unwrap! (map-get? voxels { x: x, y: y, z: z }) ERR-VOXEL-NOT-FOUND)))
    (asserts! (is-eq (get owner voxel) tx-sender) ERR-NOT-VOXEL-OWNER)
    (map-set voxels
      { x: x, y: y, z: z }
      (merge voxel { owner: recipient, last-maintained: block-height, decayed: false })
    )
    (map-set owner-voxel-count tx-sender
      (let ((cnt (get-voxel-count tx-sender)))
        (if (> cnt u0) (- cnt u1) u0)
      )
    )
    (map-set owner-voxel-count recipient (+ (get-voxel-count recipient) u1))
    (ok true)
  )
)

;; Submit a governance proposal anchored to a spatial region
(define-public (submit-proposal
  (title (string-ascii 64))
  (description (string-ascii 512))
  (voxel-x uint) (voxel-y uint) (voxel-z uint)  ;; anchor voxel (must be owned by proposer)
  (rx-min uint) (rx-max uint)
  (ry-min uint) (ry-max uint)
  (rz-min uint) (rz-max uint))
  (let (
    (anchor (unwrap! (map-get? voxels { x: voxel-x, y: voxel-y, z: voxel-z }) ERR-VOXEL-NOT-FOUND))
    (power (voxel-power voxel-x voxel-y voxel-z tx-sender))
    (pid (+ (var-get proposal-nonce) u1))
  )
    (asserts! (is-eq (get owner anchor) tx-sender) ERR-NOT-VOXEL-OWNER)
    (asserts! (not (get decayed anchor)) ERR-NOT-AUTHORIZED)
    (asserts! (>= power MIN-PROPOSAL-POWER) ERR-INSUFFICIENT-POWER)
    (asserts! (and (<= rx-min rx-max) (<= ry-min ry-max) (<= rz-min rz-max)) ERR-INVALID-COORDS)
    (var-set proposal-nonce pid)
    (map-set proposals pid
      {
        proposer: tx-sender,
        title: title,
        description: description,
        region-x-min: rx-min,
        region-x-max: rx-max,
        region-y-min: ry-min,
        region-y-max: ry-max,
        region-z-min: rz-min,
        region-z-max: rz-max,
        votes-for: u0,
        votes-against: u0,
        start-block: block-height,
        end-block: (+ block-height VOTING-PERIOD),
        executed: false
      }
    )
    (ok pid)
  )
)

;; Vote on a proposal using the power from a specific voxel you own.
;; Voxels inside the proposal region receive their full power;
;; voxels outside the region still vote but at half power (rounded down).
(define-public (vote (proposal-id uint) (voxel-x uint) (voxel-y uint) (voxel-z uint) (support bool))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    (voxel (unwrap! (map-get? voxels { x: voxel-x, y: voxel-y, z: voxel-z }) ERR-VOXEL-NOT-FOUND))
    (already-voted (default-to false (map-get? has-voted { proposal-id: proposal-id, voter: tx-sender })))
    (raw-power (voxel-power voxel-x voxel-y voxel-z tx-sender))
    (in-reg (in-region?
      voxel-x voxel-y voxel-z
      (get region-x-min proposal) (get region-x-max proposal)
      (get region-y-min proposal) (get region-y-max proposal)
      (get region-z-min proposal) (get region-z-max proposal)))
    (effective-power (if in-reg raw-power (/ raw-power u2)))
  )
    (asserts! (is-eq (get owner voxel) tx-sender) ERR-NOT-VOXEL-OWNER)
    (asserts! (not already-voted) ERR-ALREADY-VOTED)
    (asserts! (<= block-height (get end-block proposal)) ERR-PROPOSAL-CLOSED)
    (asserts! (not (get decayed voxel)) ERR-NOT-AUTHORIZED)
    (asserts! (> effective-power u0) ERR-INSUFFICIENT-POWER)
    (map-set has-voted { proposal-id: proposal-id, voter: tx-sender } true)
    (map-set proposals proposal-id
      (if support
        (merge proposal { votes-for: (+ (get votes-for proposal) effective-power) })
        (merge proposal { votes-against: (+ (get votes-against proposal) effective-power) })
      )
    )
    (ok effective-power)
  )
)

;; Mark a proposal as executed (contract owner only, after voting ends)
(define-public (execute-proposal (proposal-id uint))
  (let ((proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> block-height (get end-block proposal)) ERR-PROPOSAL-CLOSED)
    (asserts! (not (get executed proposal)) ERR-NOT-AUTHORIZED)
    (map-set proposals proposal-id (merge proposal { executed: true }))
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-voxel (x uint) (y uint) (z uint))
  (map-get? voxels { x: x, y: y, z: z })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-voting-power (x uint) (y uint) (z uint) (who principal))
  (ok (voxel-power x y z who))
)

(define-read-only (get-owner-voxel-count (who principal))
  (ok (get-voxel-count who))
)

(define-read-only (get-total-voxels)
  (ok (var-get total-voxels))
)

(define-read-only (get-proposal-count)
  (ok (var-get proposal-nonce))
)

(define-read-only (has-principal-voted (proposal-id uint) (who principal))
  (ok (default-to false (map-get? has-voted { proposal-id: proposal-id, voter: who })))
)

(define-read-only (is-proposal-passing (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal (ok (> (get votes-for proposal) (get votes-against proposal)))
    ERR-PROPOSAL-NOT-FOUND
  )
)
