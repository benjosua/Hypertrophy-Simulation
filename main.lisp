;; hypertrophy simulation based on stimulating reps, CNS fatigue, and inflammation

(defconstant +atrophy-onset-days+ 2.0)
(defconstant +repair-capacity-per-day+ 2.0)  ;; Repair rate for structural damage
(defconstant +fascicle-decay-rate+ 2.0)      ;; sarcomeres lost faster than myofibrils
;; recovery times: 2 sets=48h, 4 sets>48h, 6-8 sets>96h
(defconstant +base-recovery-hours+ 24.0)
(defconstant +inflammation-threshold+ 6.0)  ;; ~3 squat sets triggers inflammation

;; light loads can't fully recruit motor units even at failure
(defconstant +light-load-mur-ceiling+ 0.85)
(defconstant +very-light-load-mur-ceiling+ 0.70)  ;; 30RM+ even lower

;; overreaching from accumulated fatigue
(defconstant +overreaching-threshold+ 3.0)
(defconstant +overtraining-threshold+ 5.0)

;; type II fibers atrophy faster (not used daily)
(defconstant +fast-twitch-atrophy-multiplier+ 1.6)
(defconstant +slow-twitch-atrophy-multiplier+ 0.7)

;; fascicle gains dominate early in training
(defconstant +early-training-sarco-bonus+ 2.5)
(defconstant +early-training-weeks-cutoff+ 4.0)

;; sleep deprivation penalties
(defconstant +sleep-deprivation-cns-penalty+ 0.25)
(defconstant +sleep-deprivation-recovery-penalty+ 0.6)

;; collagen deposited from severe chronic damage
(defconstant +collagen-deposition-threshold+ 4.0)
(defconstant +collagen-accumulation-rate+ 0.02)

;; short rest periods reduce MPS
(defconstant +short-rest-threshold-seconds+ 90)
(defconstant +short-rest-mps-penalty+ 0.7)
(defconstant +short-rest-cns-carryover+ 0.5)

;; aerobic exercise: damage but no hypertrophy stimulus
(defconstant +aerobic-hypertrophy-stimulus+ 0.05)
(defconstant +aerobic-damage-factor+ 0.8)

;; individual variation in damage response
(defconstant +high-responder-damage-mult+ 0.6)
(defconstant +low-responder-damage-mult+ 1.8)

;; drop sets cause severe CNS fatigue
(defconstant +drop-set-cns-penalty+ 0.6)
(defconstant +drop-set-lighter-load-penalty+ 0.8)

(defstruct muscle-state
  (myofibrillar-mass 100.0)
  (fascicle-length 100.0)
  (structural-damage 0.0)
  (calcium-ion-fatigue 0.0)
  (inflammation-active nil)
  (inflammation-hours-remaining 0.0)  ;; Track inflammation duration
  (days-since-stimulus 0.0)
  (hours-in-mps-window 0.0)
  (accumulated-stimulus-quality 0.0)  ;; Track quality of stimulus for growth
  (training-age-weeks 0.0)
  (accumulated-weekly-sets 0)  ;; Track volume for recovery calculation
  (hours-since-last-workout 0.0)
  (last-workout-stretch-biased nil)   ;; Track if last workout was stretch-biased
  (peak-mass-achieved 100.0)          ;; Muscle memory: highest mass ever achieved
  (peak-length-achieved 100.0)        ;; Muscle memory: highest length ever achieved  
  (type-ii-proportion 0.5)            ;; Fiber type distribution (affects fatigue/growth)
  (accumulated-damage-weeks 0.0)      ;; For overreaching/overtraining detection
  (in-overreaching-state nil)         ;; Overreaching blocks adaptations
  (motor-unit-recruitment-ability 1.0) ;; Trained ability to recruit HTMUs (0.7-1.0)
  (collagen-content 0.0)              ;; Accumulated collagen from severe damage (impairs strength/mass ratio)
  (crossover-fatigue 0.0)             ;; Fatigue transferred from opposite limb training
  ;; individual variation in damage response
  (damage-susceptibility 1.0)         ;; 0.6 (low responder) to 1.8 (high responder)
  ;; Rest period tracking
  (last-set-rest-seconds 180)         ;; Track rest period for short-rest penalty
  ;; Aerobic training interference
  (days-since-aerobic 999.0))         ;; Track aerobic exercise for interference effect

(defstruct systemic-state
  (supraspinal-fatigue 0.0) ;; 0.0 to 1.0 scale
  (muscle-map (make-hash-table :test 'equal))
  ;; sleep deprivation
  (sleep-deprived nil)
  (crossover-fatigue-pool 0.0)
  ;; individual variation
  (responder-type 'average)
  ;; block periodization
  (current-training-block 'hypertrophy) ;; 'strength, 'hypertrophy, 'endurance, 'deload
  (weeks-in-block 0))

(defvar *subject* (make-systemic-state))

(defstruct exercise-profile 
  prime-movers 
  stability 
  stretch-bias
  (typical-rep-range 'moderate)   ;; 'heavy (1-5), 'moderate (6-15), 'light (16-30+), 'very-light (30+)
  (contraction-mode 'normal))     ;; 'normal, 'eccentric-only, 'concentric-only

(defvar *exercise-db* (make-hash-table :test 'equal))

(defun register-exercise (name primes stability stretch-bias &optional (rep-range 'moderate))
  (setf (gethash name *exercise-db*)
        (make-exercise-profile :prime-movers primes
                               :stability stability
                               :stretch-bias stretch-bias
                               :typical-rep-range rep-range)))

;; Register basic movements (with rep-range: 'heavy, 'moderate, or 'light)
(register-exercise 'squat '(quadriceps gluteus) 0.7 t 'moderate)
(register-exercise 'leg-extension '(quadriceps) 0.9 nil 'moderate)
(register-exercise 'bench '(pectorals triceps) 0.8 nil 'moderate)
(register-exercise 'flye '(pectorals) 0.5 t 'moderate) ;; Unstable, high stretch

(defun get-muscle (name)
  "Get or create a muscle state. New muscles inherit current responder type's damage susceptibility."
  (let ((map (systemic-state-muscle-map *subject*)))
    (or (gethash name map) 
        (let ((new-muscle (make-muscle-state)))
          ;; Initialize damage susceptibility based on current responder type
          (setf (muscle-state-damage-susceptibility new-muscle)
                (case (systemic-state-responder-type *subject*)
                  (high-responder +high-responder-damage-mult+)
                  (low-responder +low-responder-damage-mult+)
                  (otherwise 1.0)))
          (setf (gethash name map) new-muscle)))))

;; set effectiveness: first set causes same growth as next 5 sets combined
(defun calculate-set-effectiveness (n)
  (case n 
    (0 1.00)  ;; Set 1: 100% effectiveness
    (1 0.35)  ;; Set 2: Massive drop off
    (2 0.20)  ;; Set 3: Diminishing
    (3 0.15)  ;; Set 4
    (4 0.10)  ;; Set 5
    (otherwise 0.05))) ;; Junk volume territory

(defun simulate-set (muscle exercise-profile rir set-n)
  (let* ((state (get-muscle muscle))
         (is-inflamed (muscle-state-inflammation-active state))
         (local-fatigue (muscle-state-calcium-ion-fatigue state))
         (is-overreaching (muscle-state-in-overreaching-state state))
         ;; recovery check
         (last-workout-sets (muscle-state-accumulated-weekly-sets state))
         (hours-since (muscle-state-hours-since-last-workout state))
         (rep-range (exercise-profile-typical-rep-range exercise-profile))
         ;; recovery needed scales with sets and load type
         (light-load-penalty (case rep-range 
                              (light 24.0) 
                              (very-light 48.0)  ;; Much longer recovery needed
                              (otherwise 0.0)))
         (sleep-recovery-mult (if (systemic-state-sleep-deprived *subject*)
                                 +sleep-deprivation-recovery-penalty+
                                 1.0))
         (recovery-needed (* (+ +base-recovery-hours+ 
                               light-load-penalty
                               (case last-workout-sets
                                 ((0 1 2) 24.0)   ;; 1-2 sets: ~48h total
                                 ((3 4) 48.0)     ;; 3-4 sets: >48h (72h total)
                                 ((5 6) 72.0)     ;; 5-6 sets: >72h (96h total)  
                                 (otherwise 96.0))) ;; 7+ sets: >96h (120h total)
                            (/ 1.0 sleep-recovery-mult)))  ;; Sleep deprivation extends recovery
         (recovery-ratio (if (and (> last-workout-sets 0) (> recovery-needed 0))
                            (min 1.0 (/ hours-since recovery-needed))
                            1.0))
         ;; CNS fatigue reduces motor unit recruitment
         (cns-level (min 1.0 (systemic-state-supraspinal-fatigue *subject*)))
         (crossover-fatigue (muscle-state-crossover-fatigue state))
         (total-cns-fatigue (min 1.0 (+ cns-level (* crossover-fatigue 0.5))))
         ;; Intra-workout CNS penalty is less severe than inter-workout
         ;; Using 1.5 exponent instead of 2.0 for smoother degradation
         (cns-penalty (max 0.25 (expt (max 0.01 (- 1.0 total-cns-fatigue)) 1.5)))
         (local-penalty (max 0.0 (- 1.0 local-fatigue)))
         ;; Recovery penalty - training before recovered reduces stimulus quality significantly
         (recovery-penalty (if (< recovery-ratio 0.7) 
                              (+ 0.3 (* 0.7 recovery-ratio))
                              1.0))
         (tension (* local-penalty cns-penalty recovery-penalty))
         
         ;; light loads cap MUR even at failure
         (mur-ceiling (case rep-range
                       (heavy 1.0)
                       (moderate 0.95)
                       (light +light-load-mur-ceiling+)
                       (very-light +very-light-load-mur-ceiling+)
                       (otherwise 0.95)))
         (sleep-mur-penalty (if (systemic-state-sleep-deprived *subject*)
                               (- 1.0 +sleep-deprivation-cns-penalty+)
                               1.0))
         (trained-mur-ability (muscle-state-motor-unit-recruitment-ability state))
         ;; Base MUR calculation with ceiling
         (base-mur (max 0.0 (- 0.95 (* rir 0.1) (* 0.2 (- 1.0 (exercise-profile-stability exercise-profile))))))
         (mur (min mur-ceiling (* base-mur trained-mur-ability sleep-mur-penalty)))
         (effectiveness (calculate-set-effectiveness set-n))
         (overreaching-penalty (if is-overreaching 0.3 1.0))
         ;; very light loads can't cause venous occlusion
         (very-light-stimulus-penalty (case rep-range
                                        (very-light 0.35)
                                        (otherwise 1.0)))
         (net-stimulus (* mur tension effectiveness overreaching-penalty very-light-stimulus-penalty))
         
         ;; damage: stretch exercises, low RIR, later sets still accumulate damage
         (stretch-multiplier (if (exercise-profile-stretch-bias exercise-profile) 2.2 1.0))
         (rir-damage-mult (+ 1.0 (* 0.5 (- 3 (min rir 3)))))
         ;; damage floor at 50% - junk volume still damages
         (damage-effectiveness (max 0.5 (calculate-set-effectiveness set-n)))
         (individual-damage-mult (muscle-state-damage-susceptibility state))
         (damage (* 0.45 stretch-multiplier rir-damage-mult damage-effectiveness individual-damage-mult)))

    ;; local fatigue (calcium ion) - light loads cause more despite similar hypertrophy
    (let ((rep-range-fatigue-mult 
           (case (exercise-profile-typical-rep-range exercise-profile)
             (heavy 0.7)
             (moderate 1.0)
             (light 1.5)
             (otherwise 1.0))))
      (incf (muscle-state-calcium-ion-fatigue state) (* 0.12 rep-range-fatigue-mult)))
    (incf (muscle-state-structural-damage state) damage)

    ;; trigger MPS if stimulus is sufficient
    (when (> net-stimulus 0.01)
      (setf (muscle-state-days-since-stimulus state) 0.0)
      (setf (muscle-state-hours-in-mps-window state) 
            (max (muscle-state-hours-in-mps-window state) 48.0))
      (incf (muscle-state-accumulated-stimulus-quality state) net-stimulus))
    
    ;; inflammation from high accumulated damage
    (when (> (muscle-state-structural-damage state) +inflammation-threshold+)
      (setf (muscle-state-inflammation-active state) t)
      ;; Duration scales non-linearly - very high damage = very long inflammation
      ;; This captures the "junk volume" effect where excessive sets cause disproportionate damage
      (let ((inflammation-duration (* (expt (muscle-state-structural-damage state) 1.3) 35.0)))
        (setf (muscle-state-inflammation-hours-remaining state) 
              (max (muscle-state-inflammation-hours-remaining state)
                   inflammation-duration))))

    ;; Return effective stimulus (reduced if inflamed - MPS goes to repair not growth)
    (if is-inflamed
        (* net-stimulus 0.15) ;; Stimulus mostly goes to repair
        net-stimulus)))

(defun perform-workout (exercise sets rir)
  (let ((profile (gethash exercise *exercise-db*)))
    ;; At start of workout, record this workout's volume for recovery tracking
    (dolist (m (exercise-profile-prime-movers profile))
      (let ((state (get-muscle m)))
        ;; Store the number of sets in THIS workout for recovery calculation
        (setf (muscle-state-accumulated-weekly-sets state) sets)
        (setf (muscle-state-hours-since-last-workout state) 0.0)
        ;; Track if this is a stretch-biased exercise for growth calculation
        (setf (muscle-state-last-workout-stretch-biased state) 
              (exercise-profile-stretch-bias profile))))
    
    ;; (format t "    -> Doing ~a (~a sets)...~%" exercise sets)
    (dotimes (n sets)
      (dolist (m (exercise-profile-prime-movers profile))
        (simulate-set m profile rir n))
      ;; CNS fatigue accumulates per set
      (incf (systemic-state-supraspinal-fatigue *subject*) 0.12))))

;; CNS recovery: exponential decay, ~6h half-life
(defun recover-and-adapt (hours)
  (let ((days (/ hours 24.0)))
    
    ;; CNS recovery: ~6h half-life
    (setf (systemic-state-supraspinal-fatigue *subject*) 
          (* (systemic-state-supraspinal-fatigue *subject*) 
             (expt 0.5 (/ hours 6.0))))

    (maphash
     (lambda (k state)
       (declare (ignore k))
       (let ((mps-hours (muscle-state-hours-in-mps-window state))
             (repair-per-hour (/ +repair-capacity-per-day+ 24.0)))

         (incf (muscle-state-days-since-stimulus state) days)
         (incf (muscle-state-training-age-weeks state) (/ days 7.0))
         (incf (muscle-state-hours-since-last-workout state) hours)
         ;; Track days since aerobic for interference effect
         (incf (muscle-state-days-since-aerobic state) days)

         ;; Structural damage repair (happens regardless of inflammation)
         (when (> (muscle-state-structural-damage state) 0)
           (decf (muscle-state-structural-damage state) (* repair-per-hour hours))
           (when (<= (muscle-state-structural-damage state) 0)
             (setf (muscle-state-structural-damage state) 0.0)))

         ;; Inflammation clears when damage is repaired below threshold
         (when (and (muscle-state-inflammation-active state)
                    (<= (muscle-state-structural-damage state) (* +inflammation-threshold+ 0.5)))
           (setf (muscle-state-inflammation-active state) nil)
           (setf (muscle-state-inflammation-hours-remaining state) 0.0))

         ;; growth during MPS window (if inflamed, MPS goes to repair)
         (when (> mps-hours 0)
           (let* ((time-in-window (min hours mps-hours))
                  (growth-fraction (/ time-in-window 48.0))
                  ;; scale growth by stimulus quality
                  (stimulus-quality (muscle-state-accumulated-stimulus-quality state))
                  (quality-multiplier (min 2.0 (expt (max 0.1 (* 0.6 stimulus-quality)) 0.4)))
                  (base-growth (* 1.0 quality-multiplier))
                  (training-weeks (muscle-state-training-age-weeks state))
                  ;; fascicle gains dominate early in training
                  (early-training-p (< training-weeks +early-training-weeks-cutoff+))
                  (sarco-pot (if early-training-p
                                (* +early-training-sarco-bonus+ (max 0.6 (- 1.0 (* 0.05 training-weeks))))
                                (max 0.3 (- 1.0 (* 0.025 training-weeks)))))
                  (stretch-sarco-bonus (if (muscle-state-last-workout-stretch-biased state) 1.5 1.0))
                  (myo-ratio (if early-training-p 0.35 0.6))
                  (sarco-ratio (if early-training-p 0.65 0.4))
                  (myo-growth (* base-growth myo-ratio growth-fraction))
                  (sarco-growth (* base-growth sarco-ratio sarco-pot stretch-sarco-bonus growth-fraction)))

             ;; inflammation: growth reduced (MPS goes to repair)
             (if (muscle-state-inflammation-active state)
                 (progn
                   (incf (muscle-state-myofibrillar-mass state) (* myo-growth 0.1))
                   (incf (muscle-state-fascicle-length state) (* sarco-growth 0.1)))
                 (progn
                   (incf (muscle-state-myofibrillar-mass state) myo-growth)
                   (incf (muscle-state-fascicle-length state) sarco-growth)))
             
             (decf (muscle-state-hours-in-mps-window state) time-in-window)
             ;; Reset accumulated stimulus quality when MPS window closes
             (when (<= (- mps-hours time-in-window) 0)
               (setf (muscle-state-accumulated-stimulus-quality state) 0.0))))

         ;; calcium-ion fatigue recovery (half-life ~1-2 days)
         (setf (muscle-state-calcium-ion-fatigue state)
               (max 0.0 (* (muscle-state-calcium-ion-fatigue state) (expt 0.5 (* days 0.7)))))
         
         ;; crossover fatigue recovery
         (setf (muscle-state-crossover-fatigue state)
               (max 0.0 (* (muscle-state-crossover-fatigue state) (expt 0.5 (* days 0.5)))))

         ;; atrophy: exponential decay, fastest losses early
         (when (and (> (muscle-state-days-since-stimulus state) +atrophy-onset-days+)
                    (<= mps-hours 0))
           (let* ((excess (- (muscle-state-days-since-stimulus state) +atrophy-onset-days+))
                  (current-mass (muscle-state-myofibrillar-mass state))
                  (current-length (muscle-state-fascicle-length state))
                  (mass-floor 100.0)
                  (length-floor 100.0)
                  ;; type II fibers atrophy faster
                  (type-ii-prop (muscle-state-type-ii-proportion state))
                  (fiber-type-atrophy-mult (+ (* type-ii-prop +fast-twitch-atrophy-multiplier+)
                                             (* (- 1.0 type-ii-prop) +slow-twitch-atrophy-multiplier+)))
                  (decay-constant (* 0.08 fiber-type-atrophy-mult))
                  (mass-above-floor (max 0 (- current-mass mass-floor)))
                  (length-above-floor (max 0 (- current-length length-floor)))
                  ;; fascicles atrophy faster than myofibrils
                  (mass-loss (min mass-above-floor (* mass-above-floor decay-constant days)))
                  (length-loss (min length-above-floor (* length-above-floor decay-constant +fascicle-decay-rate+ days))))
             (decf (muscle-state-myofibrillar-mass state) mass-loss)
             (decf (muscle-state-fascicle-length state) length-loss)))
         
         ;; collagen from severe damage (doesn't fully clear)
         (when (> (muscle-state-structural-damage state) +collagen-deposition-threshold+)
           (let ((excess-damage (- (muscle-state-structural-damage state) +collagen-deposition-threshold+)))
             (incf (muscle-state-collagen-content state) 
                   (* excess-damage +collagen-accumulation-rate+ days))))
         
         ;; track peak mass/length for muscle memory
         (setf (muscle-state-peak-mass-achieved state)
               (max (muscle-state-peak-mass-achieved state)
                    (muscle-state-myofibrillar-mass state)))
         (setf (muscle-state-peak-length-achieved state)
               (max (muscle-state-peak-length-achieved state)
                    (muscle-state-fascicle-length state)))
         
         ;; MUR ability improves with training (persists during detraining)
         (when (> mps-hours 0)
           (setf (muscle-state-motor-unit-recruitment-ability state)
                 (min 1.0 (+ (muscle-state-motor-unit-recruitment-ability state) 
                            (* 0.002 days)))))
         
         ;; overreaching detection
         (incf (muscle-state-accumulated-damage-weeks state) 
               (* (muscle-state-structural-damage state) (/ days 7.0)))
         ;; Decay accumulated damage over time
         (setf (muscle-state-accumulated-damage-weeks state)
               (* (muscle-state-accumulated-damage-weeks state) (expt 0.9 days)))
         ;; Enter/exit overreaching state
         (setf (muscle-state-in-overreaching-state state)
               (> (muscle-state-accumulated-damage-weeks state) +overreaching-threshold+))))
     (systemic-state-muscle-map *subject*))))

;; muscle memory: regaining lost mass is faster due to retained MUR ability
(defun calculate-muscle-memory-bonus (state)
  "Returns a growth multiplier based on prior training history"
  (let* ((current-mass (muscle-state-myofibrillar-mass state))
         (peak-mass (muscle-state-peak-mass-achieved state))
         ;; If current mass is below peak, regaining is faster
         (mass-deficit (max 0 (- peak-mass current-mass)))
         ;; Bonus scales with how far below peak we are
         (regain-bonus (if (> mass-deficit 0)
                          (+ 1.0 (* 0.5 (/ mass-deficit peak-mass)))
                          1.0)))
    regain-bonus))

(defun reset-subject ()
  (setf *subject* (make-systemic-state)))

(defun get-muscle-mass (name)
  (muscle-state-myofibrillar-mass (get-muscle name)))

;; eccentric phase contributes less than concentric (~50% MU recruitment)
(defun calculate-eccentric-contribution (exercise-profile)
  "Eccentric recruits ~50% MUs, only 20% of muscle trained."
  (case (exercise-profile-contraction-mode exercise-profile)
    (eccentric-only 0.4)   ;; Higher mechanical tension per fiber but fewer fibers
    (concentric-only 0.85) ;; Misses some stimulus but still good MUR
    (otherwise 1.0)))      ;; Normal training gets benefit from both phases

;; crossover fatigue: training one limb affects opposite limb via CNS
(defun apply-crossover-fatigue (trained-muscle fatigue-amount)
  "Crossover fatigue affects other muscles via CNS."
  (maphash
   (lambda (k state)
     (unless (eq k trained-muscle)
       (incf (muscle-state-crossover-fatigue state) (* fatigue-amount 0.35))))
   (systemic-state-muscle-map *subject*))
  ;; Also increase systemic supraspinal fatigue pool
  (incf (systemic-state-crossover-fatigue-pool *subject*) (* fatigue-amount 0.2)))

;; sleep deprivation: reduces MUR and impairs recovery
(defun set-sleep-deprived (is-deprived)
  "Set subject's sleep deprivation state"
  (setf (systemic-state-sleep-deprived *subject*) is-deprived))

(defun get-sleep-penalty ()
  "Returns recovery and MUR penalty based on sleep state"
  (if (systemic-state-sleep-deprived *subject*)
      (values +sleep-deprivation-cns-penalty+ +sleep-deprivation-recovery-penalty+)
      (values 0.0 1.0)))

;; collagen accumulation impairs strength-to-mass ratio
(defun calculate-strength-efficiency (muscle)
  "Returns the effective strength per unit mass (reduced by collagen content)"
  (let* ((state (get-muscle muscle))
         (collagen (muscle-state-collagen-content state)))
    ;; Each unit of collagen reduces efficiency by ~3%
    (max 0.5 (- 1.0 (* collagen 0.03)))))

;; MPS goes to repair first; only excess drives hypertrophy
(defun calculate-mps-allocation (state stimulus damage)
  "MPS goes to repair first; only excess drives hypertrophy."
  (let* ((repair-demand (* damage 1.5))
         (total-mps-capacity stimulus)
         (mps-for-repair (min repair-demand total-mps-capacity))
         (mps-for-growth (max 0 (- total-mps-capacity mps-for-repair))))
    (values mps-for-growth mps-for-repair)))

;; aerobic exercise causes damage and MPS but NOT hypertrophy (MPS goes to repair)
(defun perform-aerobic-workout (muscle intensity-minutes)
  "Aerobic: causes damage and MPS but NOT hypertrophy. Atrophy continues."
  (let* ((state (get-muscle muscle))
         (damage (* +aerobic-damage-factor+ 
                   (muscle-state-damage-susceptibility state)
                   (/ intensity-minutes 30.0)))
         (mps-for-repair-only (* damage 1.2)))
    (declare (ignore mps-for-repair-only))
    (incf (muscle-state-structural-damage state) damage)
    (when (> (muscle-state-structural-damage state) +inflammation-threshold+)
      (setf (muscle-state-inflammation-active state) t)
      (setf (muscle-state-inflammation-hours-remaining state)
            (max (muscle-state-inflammation-hours-remaining state) 72.0)))
    ;; no MPS window for growth - aerobic = repair only
    (setf (muscle-state-accumulated-stimulus-quality state) 0.0)
    (setf (muscle-state-days-since-aerobic state) 0.0)
    ;; atrophy clock keeps running
    ))

;; short rests (<90s) reduce MPS response
(defun perform-workout-with-rest (exercise sets rir rest-seconds)
  "Short rests (<90s) reduce MPS response."
  (let* ((profile (gethash exercise *exercise-db*))
         (is-short-rest (< rest-seconds +short-rest-threshold-seconds+))
         (cns-carryover-mult (if is-short-rest +short-rest-cns-carryover+ 0.15)))
    ;; Record rest period for later analysis
    (dolist (m (exercise-profile-prime-movers profile))
      (setf (muscle-state-last-set-rest-seconds (get-muscle m)) rest-seconds))
    ;; Perform workout with modified CNS recovery between sets
    (dolist (m (exercise-profile-prime-movers profile))
      (let ((state (get-muscle m)))
        (setf (muscle-state-accumulated-weekly-sets state) sets)
        (setf (muscle-state-hours-since-last-workout state) 0.0)
        (setf (muscle-state-last-workout-stretch-biased state)
              (exercise-profile-stretch-bias profile))))
    (dotimes (n sets)
      (dolist (m (exercise-profile-prime-movers profile))
        (simulate-set m profile rir n))
      ;; CNS accumulation
      (incf (systemic-state-supraspinal-fatigue *subject*) 0.18)
      (when (< n (1- sets))
        (let ((rest-hours (/ rest-seconds 3600.0)))
          (setf (systemic-state-supraspinal-fatigue *subject*)
                (* (systemic-state-supraspinal-fatigue *subject*)
                   (+ cns-carryover-mult (* (- 1.0 cns-carryover-mult) 
                                            (expt 0.5 (/ rest-hours 0.1)))))))))
    ;; Apply short rest MPS penalty to accumulated stimulus quality
    (when is-short-rest
      (dolist (m (exercise-profile-prime-movers profile))
        (let ((state (get-muscle m)))
          (setf (muscle-state-accumulated-stimulus-quality state)
                (* (muscle-state-accumulated-stimulus-quality state) +short-rest-mps-penalty+)))))))

;; drop sets: CNS fatigue accumulates, lighter loads at end cause more fatigue
(defun perform-drop-set (exercise initial-rir drops)
  "Drop set: CNS fatigue severe, light loads at end cause more fatigue."
  (let* ((profile (gethash exercise *exercise-db*))
         ;; Create modified profiles for lighter loads in drops
         (drop-profiles (loop for i from 0 below drops
                             collect (make-exercise-profile 
                                     :prime-movers (exercise-profile-prime-movers profile)
                                     :stability (exercise-profile-stability profile)
                                     :stretch-bias (exercise-profile-stretch-bias profile)
                                     :typical-rep-range (case i 
                                                         (0 'light)      ;; First drop: light
                                                         (otherwise 'very-light)))))) ;; Subsequent: very light
    ;; Initial set to failure
    (dolist (m (exercise-profile-prime-movers profile))
      (let ((state (get-muscle m)))
        (setf (muscle-state-accumulated-weekly-sets state) (1+ drops))
        (setf (muscle-state-hours-since-last-workout state) 0.0)))
    ;; Main set
    (dolist (m (exercise-profile-prime-movers profile))
      (simulate-set m profile initial-rir 0))
    (incf (systemic-state-supraspinal-fatigue *subject*) 0.18)
    ;; drops: no rest, severe CNS penalty
    (loop for i from 0 below drops
          for drop-profile in drop-profiles
          do (progn
               ;; CNS stays HIGH - no recovery time
               (setf (systemic-state-supraspinal-fatigue *subject*)
                     (min 1.0 (* (systemic-state-supraspinal-fatigue *subject*) 
                                (+ 1.0 +drop-set-cns-penalty+))))
               ;; Perform drop with impaired stimulus
               (dolist (m (exercise-profile-prime-movers drop-profile))
                 (simulate-set m drop-profile 0 (1+ i)))  ;; To failure, set# increases
               (incf (systemic-state-supraspinal-fatigue *subject*) 0.18)))))

;; individual variation: some people experience more damage than others
(defun set-responder-type (type)
  "High-responders can train more frequently, low-responders need more recovery."
  (setf (systemic-state-responder-type *subject*) type)
  ;; Update damage susceptibility for all muscles
  (let ((damage-mult (case type
                       (high-responder +high-responder-damage-mult+)
                       (low-responder +low-responder-damage-mult+)
                       (otherwise 1.0))))
    (maphash (lambda (k state)
               (declare (ignore k))
               (setf (muscle-state-damage-susceptibility state) damage-mult))
             (systemic-state-muscle-map *subject*))))

;; block periodization: different blocks prioritize different adaptations
(defun set-training-block (block-type)
  "Different blocks prioritize different adaptations."
  (setf (systemic-state-current-training-block *subject*) block-type)
  (setf (systemic-state-weeks-in-block *subject*) 0))

(defun advance-block-week ()
  "Advance the training block week counter."
  (incf (systemic-state-weeks-in-block *subject*)))