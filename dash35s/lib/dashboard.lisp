@const-start

(defun dashboard-header-state ()
    (list
        indicate-l-on indicate-r-on highbeam-on kickstand-down drive-mode
        stats-fault-code
        (round stats-temp-esc) (round stats-temp-battery) (round stats-temp-motor)
        light-on
        (round (secs-since 0))
        date-time
        (round (cond
            (temp-ambient-rx temp-ambient)
            ((> (get-bms-val 'bms-temp-adc-num) 4) (get-bms-val 'bms-temps-adc 4))
            (t -300.0)))))

(def dashboard-frame nil)
(def dashboard-dirty nil)
(def dashboard-slide nil)
(def dashboard-slide-source nil)
(def dashboard-slide-band nil)

(defun dashboard-compose-slide-band (y distance direction fixed-top) {
        (img-blit dashboard-slide-band dashboard-slide-source (* (- direction) distance) (- y) -1)
        (img-blit dashboard-slide-band dashboard-frame (* direction (- 480 distance)) (- y) -1)
        (if (< y fixed-top)
            (bufcpy dashboard-slide-band 5 dashboard-frame (+ 5 (* 960 y))
                (* 960 (clamp (- fixed-top y) 0 80))))
})

(defun dashboard-start-slide (direction fixed-top) {
        (if (not dashboard-slide-source) {
                (var buffers (trap (list (img-buffer 'rgb565 480 320) (img-buffer 'rgb565 480 80))))
                (if (eq (first buffers) 'exit-ok) {
                        (setq dashboard-slide-source (first (second buffers)))
                        (setq dashboard-slide-band (second (second buffers)))
                })
        })
        (if dashboard-slide-source {
                (if dashboard-slide
                    (looprange i 0 4 {
                        (var y (* 80 i))
                        (dashboard-compose-slide-band y (ix dashboard-slide 3)
                            (second dashboard-slide) (ix dashboard-slide 2))
                        (bufcpy dashboard-slide-source (+ 5 (* 960 y)) dashboard-slide-band 5 76800)
                    })
                    (img-blit dashboard-slide-source dashboard-frame 0 0 -1))
                (setq dashboard-slide (list (systime) direction fixed-top 0))
        })
})

(defun dashboard-present () {
        (if dashboard-slide {
                (var progress (/ (secs-since (first dashboard-slide)) 0.22))
                (if (>= progress 1.0) {
                        (setq dashboard-slide nil)
                        (disp-render dashboard-frame 0 0)
                } {
                        (var distance (to-i (* 480 (ease-in-out progress))))
                        (var direction (second dashboard-slide))
                        (var fixed-top (ix dashboard-slide 2))
                        (looprange i 0 4 {
                                (var y (* 80 i))
                                (dashboard-compose-slide-band y distance direction fixed-top)
                                (disp-render dashboard-slide-band 0 y)
                        })
                        (setix dashboard-slide 3 distance)
                })
        } (if dashboard-dirty (disp-render dashboard-frame 0 0)))
        (setq dashboard-dirty nil)
})

(defun dashboard-compose (image x y) {
        (img-blit dashboard-frame image x y -1)
        (setq dashboard-dirty true)
})

(def view-icon-buffers nil)

(defun view-render-icon (image x y colors) {
        (var buffer (assoc view-icon-buffers image))
        (if (not buffer) {
                (var (width height) (img-dims image))
                (setq buffer (img-buffer 'rgb565 width height))
                (setq view-icon-buffers (cons (cons image buffer) view-icon-buffers))
        })
        (img-blit buffer image 0 0 -1 (list 'palette colors))
        (dashboard-compose buffer x y)
})

(defun dashboard-header-logo ()
        (view-render-icon img-vesc 16 7 colors-vesc))

(defun dashboard-draw-header (state-last update-state redraw-static mode-buffer status-buffer) {
        (if redraw-static (dashboard-header-logo))
        (var state-ind 0)
        (if (ix update-state state-ind) {
                (if (icon-on 0)
                    (if (ix state-last state-ind)
                        (view-render-icon img-indicator-l 70 12 colors-green-icon)
                        (view-render-icon img-indicator-l 70 12 colors-dim-icon)
                    )
                    (view-render-icon img-indicator-l 70 12 colors-hidden)
                )
        })

        (var state-ind 5)
        (if (ix update-state state-ind) {
                (if (icon-on 4)
                    (if (!= (ix state-last state-ind) 0)
                        (view-render-icon img-warning 124 11 colors-red-icon)
                        (view-render-icon img-warning 124 11 colors-dim-icon)
                    )
                    (view-render-icon img-warning 124 11 colors-hidden)
                )
        })

        (if (or (ix update-state 2) (ix update-state 9)) {
                (if (icon-on 1)
                    (if light-on-is-highbeam
                        (if (ix state-last 9)
                            (view-render-icon img-highbeam 175 14 colors-blue-icon)
                            (view-render-icon img-lowbeam 175 14 colors-green-icon)
                        )
                        (cond
                            ((ix state-last 2) (view-render-icon img-highbeam 175 14 colors-blue-icon))
                            ((ix state-last 9) (view-render-icon img-lowbeam 175 14 colors-green-icon))
                            (true (view-render-icon img-lowbeam 175 14 colors-dim-icon))
                        )
                    )
                    {
                        (view-render-icon img-highbeam 175 14 colors-hidden)
                        (view-render-icon img-lowbeam 175 14 colors-hidden)
                    }
                )
        })

        (var state-ind 3)
        (if (ix update-state state-ind) {
                (if (icon-on 2)
                    (if (ix state-last state-ind)
                        (view-render-icon img-kickstand 278 14 colors-red-icon)
                        (view-render-icon img-kickstand 278 14 colors-dim-icon)
                    )
                    (view-render-icon img-kickstand 278 14 colors-hidden)
                )
        })

        (if (or (ix update-state 6) (ix update-state 7) (ix update-state 8)) {
                (if (icon-on 3)
                    (cond
                        ((> (ix state-last 6) settings-esc-hot) (view-render-icon img-temp-e 323 10 colors-red-icon))
                        ((> (ix state-last 7) settings-batt-hot) (view-render-icon img-temp-b 323 10 colors-red-icon))
                        ((> (ix state-last 8) settings-motor-hot) (view-render-icon img-temp-m 323 10 colors-red-icon))
                        (true                      (view-render-icon img-temp-b 323 10 colors-dim-icon))
                    )
                    {
                        (view-render-icon img-temp-e 323 10 colors-hidden)
                        (view-render-icon img-temp-b 323 10 colors-hidden)
                        (view-render-icon img-temp-m 323 10 colors-hidden)
                    }
                )
        })

        (var state-ind 1)
        (if (ix update-state state-ind) {
                (if (icon-on 0)
                    (if (ix state-last state-ind)
                        (view-render-icon img-indicator-r 374 12 colors-green-icon)
                        (view-render-icon img-indicator-r 374 12 colors-dim-icon)
                    )
                    (view-render-icon img-indicator-r 374 12 colors-hidden)
                )
        })

        (if (ix update-state 4) {
                (var txt (cond
                        ((eq (ix state-last 4) 0)   "R")
                        ((eq (ix state-last 4) 1)   "N")
                        ((eq (ix state-last 4) 2)   "1")
                        ((eq (ix state-last 4) 3)   "2")
                        ((eq (ix state-last 4) 4)   "3")
                        (true                       "N")
                ))

                (var imgbuf mode-buffer)
                (img-clear imgbuf color-bg)

                (ttf-txt-center txt font-48 imgbuf colors-text-aa)
                (dashboard-compose imgbuf 223 8)
        })

        (if (and (not splash-active) (or (ix update-state 10) (ix update-state 11))) {
                (var imgbuf status-buffer)
                (img-clear imgbuf color-bg)

                (var (hh mm)
                    (if (ix state-last 11)
                        (list (to-i (ix (ix state-last 11) 4)) (to-i (ix (ix state-last 11) 5)))
                        (list (mod (/ (to-i (ix state-last 10)) 3600) 24) (mod (/ (to-i (ix state-last 10)) 60) 60))
                ))

                (var str (str-merge (str-from-n hh "%02d:") (str-from-n mm "%02d")))

                (ttf-txt-center str font-16 imgbuf colors-text-aa)
                (dashboard-compose imgbuf 425 9)
        })

        (var state-ind 12)
        (if (ix update-state state-ind) {
                (var temp (to-i (ix state-last state-ind)))

                (var imgbuf status-buffer)
                (img-clear imgbuf color-bg)

                (var str (if (> temp -200)
                        (str-merge (str-from-n (to-i (u-temp (to-float temp))) "%d ")
                                   (u-temp-str))
                        "---"
                ))

                (ttf-txt-center str font-16 imgbuf colors-text-aa)
                (dashboard-compose imgbuf 425 26)
        })
})

(def page-buffer nil)
(def page-last-state nil)

(defun dashboard-page-buffer () {
    (if (not page-buffer) (setq page-buffer (img-buffer 'rgb565 480 271)))
    page-buffer
})

(defun page-number (value format)
    (str-from-n (to-float value) format))

(defun page-show (state draw force) {
    (if (or force (not-eq state page-last-state)) {
        (img-clear (dashboard-page-buffer) color-bg)
        (draw state)
        (dashboard-compose page-buffer 0 49)
        (setq page-last-state state)
    })
})

(defun page-right (buffer right baseline palette font text) {
    (var width (first (ttf-text-dims font text)))
    (ttf-text buffer (- right width) baseline palette font text)
})

(defun page-value (buffer x y number unit font palette) {
    (ttf-text buffer x y palette font number)
    (var width (first (ttf-text-dims font number)))
    (ttf-text buffer (+ x width 5) y colors-muted-aa font-16 unit)
})

(defun page-metric (x baseline label number unit font palette) {
    (ttf-text page-buffer x (- baseline (if (eq font font-32) 31 25))
        colors-muted-aa font-16 label)
    (page-value page-buffer x baseline number unit font palette)
})

(def pages nil)

(defun settings-apply-pages () {
        (var in-menu (and pages (= page-now page-num)))
        (var return-view (if in-menu (ix pages settings-return-page)))
        (var available (list page-ride page-trip page-statistics page-bms))
        (var enabled nil)
        (looprange i 0 (length available)
            (if (!= 0 (bitwise-and settings-page-mask (shl 1 i)))
                (setq enabled (cons (ix available i) enabled))))
        (setq enabled (if enabled (reverse enabled) (list page-ride)))
        (if config-map-enabled (setq enabled (append enabled (list page-map))))
        (setq page-num (length enabled))
        (setq pages (append enabled (list page-settings)))
        (if in-menu {
                (setq settings-return-page 0)
                (looprange i 0 page-num
                    (if (eq return-view (ix pages i)) (setq settings-return-page i)))
                (setq page-now page-num)
        } (if (> page-now page-num) (setq page-now 0)))
})

(defun dashboard-thread () {
        (var mode-buffer (img-buffer 'rgb565 34 40))
        (var status-buffer (img-buffer 'rgb565 46 17))
        (var update-state (map (fn (value) t) (dashboard-header-state)))
        (var state-last nil)
        (var previous-view nil)
        (var previous-page 0)
        (var previous-tab nil)
        (var previous-selection nil)
        (var previous-background nil)
        (var previous-banner nil)
        (var page-sampled-at 0)
        (if (not dashboard-frame)
            (setq dashboard-frame (img-buffer 'rgb565 480 320)))
        (setq dashboard-slide nil)
        (img-clear dashboard-frame color-bg)

        (loopwhile t {
                (var page page-now)
                (var view (ix pages page))
                (var is-ride (eq view page-ride))
                (var is-map (eq view page-map))
                (var is-settings (eq view page-settings))
                (var view-changed (not-eq view previous-view))
                (var tab (if is-settings settings-section nil))
                (var selection (if is-settings settings-row nil))
                (var tab-changed (and is-settings (not view-changed) (not-eq tab previous-tab)))
                (var selection-changed (and is-settings (not-eq selection previous-selection)))
                (var background-changed (not-eq color-bg previous-background))
                (var header-restored (and (eq previous-view page-settings) (not is-settings)))
                (var redraw-header (or view-force-static background-changed header-restored (not state-last)))
                (var banner (dashboard-banner))
                (var banner-changed (not-eq banner previous-banner))
                (var redraw-page (or view-force-pages view-changed tab-changed background-changed
                    (and previous-banner (not banner))))
                (setq view-force-static false)
                (setq view-force-pages false)

                (if (and previous-view (or view-changed tab-changed)) {
                        (var direction (cond
                            ((or tab-changed is-settings) 1)
                            (header-restored -1)
                            (t (if (<= (mod (+ page (- previous-page) page-num) page-num)
                                (/ page-num 2)) 1 -1))))
                        (dashboard-start-slide direction
                            (cond
                                (tab-changed 59)
                                ((or is-settings header-restored) 0)
                                (t 49)))
                })
                (if (and (eq previous-view page-map) (not is-map)) (map-leave))
                (if (or background-changed header-restored) {
                        (img-clear dashboard-frame color-bg)
                        (setq dashboard-dirty true)
                })
                (ride-track-current)
                (if (and view (or redraw-page is-ride is-map selection-changed
                                   (and is-settings settings-focus-at)
                                   (>= (secs-since page-sampled-at) 0.16))) {
                        (view redraw-page)
                        (setq page-sampled-at (systime))
                })
                (if (not is-settings) {
                        (var current-state (dashboard-header-state))
                        (looprange i 0 (length update-state)
                            (setix update-state i (or redraw-header
                                (not-eq (ix state-last i) (ix current-state i)))))
                        (setq state-last current-state)
                        (dashboard-draw-header state-last update-state redraw-header mode-buffer status-buffer)
                })
                (if (and banner (or dashboard-dirty banner-changed)) (notify-draw banner))
                (dashboard-present)
                (setq previous-view view)
                (setq previous-page page)
                (setq previous-tab tab)
                (setq previous-selection selection)
                (setq previous-background color-bg)
                (setq previous-banner banner)
                (sleep (cond
                    ((or dashboard-slide (and is-settings settings-focus-at)) 0.018)
                    (is-map 0.04)
                    (is-ride 0.05)
                    (t 0.08)))
        })
})

@const-end
