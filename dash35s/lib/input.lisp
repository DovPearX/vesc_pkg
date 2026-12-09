(def v0 0.0)
(def v1 0.0)
(def usb 0)

@const-start

(def input-double-timeout 0.28)
(def input-hold-time 0.85)

(defun input-button-step (index)
    (if (= index 1) 1 -1))

(defun input-decode-buttons (a b) {
        (var buttons (list
            (and (>= b 0.2) (< b 0.57))
            (and (>= b 0.57) (< b 1.0))
            (and (>= b 1.0) (< b 1.6))
            (< a 0.3)))
        (if settings-reverse-buttons (reverse buttons) buttons)
})

(defun input-click (index elapsed pending) {
        (var previous (ix pending index))
        (var view (ix pages page-now))
        (var same-view (and previous (eq (car previous) view)))
        (var page-action (btn-page-double view index))
        (var action (ix btn-actions-double index))
        (cond
            ((or (= page-now page-num) (and (not page-action) (= action 0))) {
                    (setix pending index nil)
                    (btn-short index)
            })
            ((and same-view (< (secs-since (cdr previous)) (+ input-double-timeout elapsed))) {
                    (setix pending index nil)
                    (var step (input-button-step index))
                    (cond ((eq page-action 'map-zoom) (map-change-zoom step))
                          ((eq page-action 'bms-group) (bms-step-group step))
                          (t (btn-do-action action)))
            })
            (t {
                    (if same-view (btn-short index))
                    (setix pending index (cons view (systime)))
            }))
})

(defun input-thread () {
        (var stable (list nil nil nil nil))
        (var candidate (list nil nil nil nil))
        (var pressed-at (list 0 0 0 0))
        (var held (list nil nil nil nil))
        (var pending (list nil nil nil nil))
        (loopwhile t {
                (if (connected-usb) {
                        (setq usb 1)
                        (btn-pull-en nil)
                        (looprange i 0 4 {
                                (setix stable i nil)
                                (setix candidate i nil)
                                (setix pending i nil)
                        })
                        (sleep 0.08)
                } {
                        (setq usb 0)
                        (btn-pull-en t)
                        (sleep 0.03)
                        (var sample (trap (btn-read)))
                        (btn-pull-en nil)
                        (if (eq (first sample) 'exit-ok) {
                                (var (a b) (second sample))
                                (setq v0 a)
                                (setq v1 b)
                                (var buttons (input-decode-buttons a b))
                                (looprange i 0 4 {
                                        (var raw (ix buttons i))
                                        (var down (ix stable i))
                                        (var prev (ix pending i))
                                        (if (and (eq raw (ix candidate i)) (not-eq raw down)) {
                                                (setix stable i raw)
                                                (if raw {
                                                        (setix pressed-at i (systime))
                                                        (setix held i nil)
                                                } (if (not (ix held i))
                                                        (input-click i (secs-since (ix pressed-at i)) pending)))
                                        })
                                        (setix candidate i raw)
                                        (if (and raw (ix stable i) (not (ix held i))
                                                 (>= (secs-since (ix pressed-at i)) input-hold-time)) {
                                                (setix held i true)
                                                (setix pending i nil)
                                                (if (and prev (eq (car prev) (ix pages page-now))) (btn-short i))
                                                (btn-long i)
                                        })
                                        (if (and prev (eq prev (ix pending i)) (not raw)
                                                 (not (ix stable i))
                                                 (>= (secs-since (cdr prev)) input-double-timeout)) {
                                                (setix pending i nil)
                                                (if (eq (car prev) (ix pages page-now)) (btn-short i))
                                        })
                                })
                        })
                })
        })
})

@const-end
