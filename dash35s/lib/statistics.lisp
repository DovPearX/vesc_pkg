
(def stats-battery-soc 0)
(def stats-duty 0)
(def stats-kmh 0)
(def stats-kw 0)
(def stats-temp-battery 0)
(def stats-temp-esc 0)
(def stats-temp-motor 0)
(def stats-angle-pitch 0)
(def stats-wh 0)
(def stats-wh-chg 0)
(def stats-km 0)
(def stats-fault-code 0)
(def stats-amps-avg 0)
(def stats-amps-max 0)
(def stats-amps-now 0)
(def stats-battery-ah 0)
(def stats-vin 0)
(def stats-odom 0.0)

(def stats-reset-now nil)
(def stats-kmh-max 0)
(def stats-kw-max 0)
(def stats-kw-min 0)
(def stats-vin-min nil)
(def stats-temp-battery-max 0)
(def stats-temp-esc-max 0)
(def stats-temp-motor-max 0)
(def stats-amps-now-max 0)
(def stats-amps-now-min 0)
(def stats-fault-codes-observed (list))

(def stats-speed-at nil)
(def stats-moving (list 0.0 0.0))

@const-start

(defun stats-reset-max () {
        (def stats-reset-now true)
})

(defunret list-find (haystack needle) {
        (var i 0)
        (loopwhile (< i (length haystack)) {
                (if (eq needle (ix haystack i)) (return i))
                (setq i (+ i 1))
        })
        (return nil)
})

(defun stats-thread () {
        (var last-sample (systime))
        (loopwhile t {
                (sleep 0.05)
                (var elapsed (clamp (secs-since last-sample) 0.0 0.25))
                (setq last-sample (systime))
                (if stats-reset-now {
                        (def stats-kmh-max 0)
                        (def stats-kw-max 0)
                        (def stats-kw-min 0)
                        (def stats-vin-min nil)
                        (def stats-temp-battery-max 0)
                        (def stats-temp-esc-max 0)
                        (def stats-temp-motor-max 0)
                        (def stats-amps-now-max 0)
                        (def stats-amps-now-min 0)
                        (def stats-reset-now nil)
                })

                (if (> stats-kmh stats-kmh-max) (def stats-kmh-max stats-kmh))

                (if (> stats-kw stats-kw-max) (def stats-kw-max stats-kw))

                (if (> stats-temp-battery stats-temp-battery-max) (setq stats-temp-battery-max stats-temp-battery))
                (if (> stats-temp-esc stats-temp-esc-max) (setq stats-temp-esc-max stats-temp-esc))
                (if (> stats-temp-motor stats-temp-motor-max) (def stats-temp-motor-max stats-temp-motor))

                (if (< stats-amps-now-max stats-amps-now) (def stats-amps-now-max stats-amps-now))

                (if (> stats-amps-now-min stats-amps-now) (def stats-amps-now-min stats-amps-now))

                (if (> stats-fault-code 0) {
                        (if (not (list-find stats-fault-codes-observed stats-fault-code)) {
                                (setq stats-fault-codes-observed (append stats-fault-codes-observed (list stats-fault-code)))
                        })
                })

                (var speed (abs stats-kmh))
                (if (and stats-speed-at (< (secs-since stats-speed-at) 0.6) (>= speed 1.0)) {
                        (setq stats-moving (list (+ (first stats-moving) elapsed)
                            (+ (second stats-moving) (/ (* speed elapsed) 3600.0))))
                        (if (< stats-kw stats-kw-min) (setq stats-kw-min stats-kw))
                        (if (and (> stats-vin 0.0) (or (not stats-vin-min) (< stats-vin stats-vin-min)))
                            (setq stats-vin-min stats-vin))
                })
        })
})

(def slot-catalog '(
        ("Speed"      "")
        ("Battery"    "%")
        ("Motor Amps" "A")
        ("Batt Amps"  "A")
        ("Power"      "kW")
        ("Voltage"    "V")
        ("Motor Temp" "")
        ("ESC Temp"   "")
        ("Pack Temp"  "")
        ("Duty"       "%")
        ("Trip"       "")
        ("Odometer"   "")
        ("Energy"     "Wh")
        ("Regen"      "Wh")
        ("Amp Hours"  "Ah")
        ("Peak Amps"  "A")
        ("Top Speed"  "")
        ("Pitch"      "deg")
))

(defun slot-value (i)
    (cond
        ((= i 0) (u-speed stats-kmh))
        ((= i 1) (* 100.0 stats-battery-soc))
        ((= i 2) stats-amps-now)
        ((= i 3) (if (= stats-vin 0) 0.0 (/ (* stats-kw 1000.0) stats-vin)))
        ((= i 4) stats-kw)
        ((= i 5) stats-vin)
        ((= i 6) (u-temp stats-temp-motor))
        ((= i 7) (u-temp stats-temp-esc))
        ((= i 8) (u-temp stats-temp-battery))
        ((= i 9) (* stats-duty 100.0))
        ((= i 10) (u-dist stats-km))
        ((= i 11) (u-dist stats-odom))
        ((= i 12) stats-wh)
        ((= i 13) stats-wh-chg)
        ((= i 14) stats-battery-ah)
        ((= i 15) stats-amps-max)
        ((= i 16) (u-speed stats-kmh-max))
        (t stats-angle-pitch)
))

(defun slot-unit (i)
    (cond
        ((or (= i 0) (= i 16)) (u-speed-str))
        ((or (= i 6) (= i 7) (= i 8)) (u-temp-str))
        ((or (= i 10) (= i 11)) (u-dist-str))
        (t (ix (ix slot-catalog i) 1))
))

(defun slot-label (i) (ix (ix slot-catalog i) 0))

(defun slot-fmt (i)
    (if (or (= i 1) (= i 5) (= i 9) (= i 12) (= i 13) (= i 15)
            (= i 2) (= i 3) (= i 6) (= i 7) (= i 8))
        "%.0f" "%.1f"))
