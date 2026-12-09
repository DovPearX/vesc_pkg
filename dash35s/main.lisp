@const-start

(import "pkg@://vesc_packages/lib_code_server/code_server.vescpkg" 'code-server)
(read-eval-program code-server)

(import "version.lisp" 'code-version)
(read-eval-program code-version)

(import "config.lisp" 'code-config)
(read-eval-program code-config)

(import "lib/vehicle-state.lisp" 'code-vehicle-state)
(read-eval-program code-vehicle-state)

(import "lib/colors.lisp" 'code-colors)
(read-eval-program code-colors)

(import "lib/user-settings.lisp" 'code-user-settings)
(read-eval-program code-user-settings)

(import "lib/persistent-settings.lisp" 'code-persistent-settings)
(read-eval-program code-persistent-settings)

(import "lib/statistics.lisp" 'code-statistics)
(read-eval-program code-statistics)

(import "lib/draw-utils.lisp" 'code-draw-utils)
(read-eval-program code-draw-utils)

(import "lib/input.lisp" 'code-input)
(read-eval-program code-input)

(import "lib/communication.lisp" 'code-communication)
(read-eval-program code-communication)

(import "lib/standalone.lisp" 'code-standalone)
(read-eval-program code-standalone)

(import "lib/controller.lisp" 'code-controller)
(read-eval-program code-controller)

(import "lib/dashboard.lisp" 'code-dashboard)
(read-eval-program code-dashboard)

(import "views/view_ride.lbm" 'view-ride)
(read-eval-program view-ride)
(import "views/view_trip.lbm" 'view-trip)
(read-eval-program view-trip)
(import "views/view_statistics.lbm" 'view-statistics)
(read-eval-program view-statistics)
(import "views/view_bms.lbm" 'view-bms)
(read-eval-program view-bms)
(import "views/view_map.lbm" 'view-map)
(read-eval-program view-map)
(import "views/view_settings.lbm" 'view-settings)
(read-eval-program view-settings)
(settings-apply-pages)

(import "assets/sym_vesc_37x34.bin" 'img-vesc)
(import "assets/vesclabs_260x80.bin" 'img-vesclabs)
(import "assets/highbeam_32x24.bin" 'img-highbeam)
(import "assets/lowbeam_32x24.bin" 'img-lowbeam)
(import "assets/indicator_l_34x30.bin" 'img-indicator-l)
(import "assets/indicator_r_34x30.bin" 'img-indicator-r)
(import "assets/kickstand_26x29.bin" 'img-kickstand)
(import "assets/temp_b_37x38.bin" 'img-temp-b)
(import "assets/temp_e_37x38.bin" 'img-temp-e)
(import "assets/temp_m_37x38.bin" 'img-temp-m)
(import "assets/warning_35x38.bin" 'img-warning)
(import "assets/cruise_40x36.bin" 'img-cruise)
(import "assets/charging_160x61.bin" 'img-charging)

(import "font/roboto-bold-12-4c.bin" 'font-12)
(import "font/roboto-bold-16-4c.bin" 'font-16)
(import "font/roboto-bold-24-4c.bin" 'font-24)
(import "font/roboto-bold-32-4c.bin" 'font-32)
(import "font/roboto-bold-48-4c.bin" 'font-48)
(import "font/roboto-bold-16-2c.bin" 'font-16-2c)
(import "font/roboto-bold-90-2c.bin" 'font-90)

(defun btn-do-action (a)
    (cond
        ((= a 1) (setq page-now (mod (+ page-now 1) page-num)))
        ((= a 2) (setq page-now (mod (+ page-now (- page-num 1)) page-num)))
        ((= a 3) (if (!= page-now page-num) (settings-open)))
        ((= a 4) (if (< drive-mode (- drive-mode-num 1)) (mode-set (+ drive-mode 1))))
        ((= a 5) (if (> drive-mode 0) (mode-set (- drive-mode 1))))
        ((= a 6) (setq light-on (not light-on)))
        ((= a 7) {
                (setq backlight-dim (not backlight-dim))
                (disp-set-bl (if backlight-dim settings-bl-dim settings-bl-bright))
        })
        ((= a 8) (comm-send-event 0))
        ((= a 9) (comm-send-event 2))
        (t nil)
))

(defun btn-page-double (view idx)
    (if (or (= idx 1) (= idx 2))
        (cond ((eq view page-map) 'map-zoom)
              ((and (eq view page-bms) (> (bms-cell-count) bms-cells-per-group)
                    (< (get-bms-val 'bms-msg-age) 5.0)) 'bms-group))))

(defun btn-short (idx)
    (cond
        ((= page-now page-num) (settings-menu-press idx))
        ((btn-page-double (ix pages page-now) idx) nil)
        (t (btn-do-action (ix btn-actions-short idx)))
))

(defun btn-long (idx)
    (if (= page-now page-num)
        (settings-menu-hold idx)
        (btn-do-action (ix btn-actions-long idx))))

(def notify-txt nil)
(def notify-ts 0)

(defun notify (txt) {
        (setq notify-txt txt)
        (setq notify-ts (systime))
})

(def notify-buffer nil)

(defun notify-draw (txt) {
        (if (not notify-buffer)
            (setq notify-buffer (img-buffer 'rgb565 260 34)))
        (img-clear notify-buffer color-bg)
        (img-rectangle notify-buffer 0 0 260 34 (ix colors-text-aa 1) '(rounded 6))
        (ttf-txt-center txt font-16 notify-buffer colors-text-aa)
        (dashboard-compose notify-buffer 110 143)
})

(defun dashboard-banner () {
        (if (and notify-txt (> (secs-since notify-ts) 2.5))
            (setq notify-txt nil))
        (cond
            (motor-bad "MOTOR CONFIG BAD")
            (service-mode "SERVICE")
            (t notify-txt))
})

(def splash-active nil)

(defun show-splash () {
        (setq splash-active true)
        (disp-set-bl 0)
        (disp-clear color-bg)
        (var frame (img-buffer 'rgb565 480 320))
        (var logo (img-buffer 'rgb565 260 80))
        (var imgbuf (img-buffer 'indexed4 240 22))
        (var pieces nil)
        (img-clear logo)
        (img-blit logo img-vesclabs 0 0 -1 (list 'palette (list color-bg 0xF05A22 0xF05A22 0xFBFCFC)))
        (img-clear imgbuf)
        (ttf-txt-center splash-version font-16 imgbuf)

        (looprange index 0 13 {
                (var piece (img-buffer 'rgb565 20 80))
                (looprange row 0 80 {
                        (bufcpy piece (+ 5 (* row 40)) logo (+ 5 (* row 520) (* index 40)) 40)
                })
                (setq pieces (append pieces (list piece)))
        })
        (free logo)

        (looprange step 0 44 {
                (img-clear frame color-bg)
                (looprange index 0 13 {
                        (var age (- step (mod (* index 5) 7)))
                        (var progress (clamp (/ age 20.0) 0.0 1.0))
                        (var remaining (- 1.0 (* progress progress)))
                        (var impact (- age 20))
                        (var bounce (if (and (> impact 0) (< impact 14)) (* -7.0 (sin (* impact 0.8)) (/ (- 14 impact) 14.0)) 0.0))
                        (var direction (if (= (mod index 2) 0) -1 1))
                        (var vertical (- (mod index 3) 1))
                        (var x (+ 110 (* index 20) (to-i (* direction (+ (* 420 remaining) bounce)))))
                        (var y (+ 100 (to-i (* vertical (+ (* 240 remaining) (* bounce 0.4))))))
                        (img-blit frame (ix pieces index) x y 0)
                })
                (if (>= step 38) (img-blit frame imgbuf 120 282 0 (list 'palette colors-text-aa)))
                (disp-render frame 0 0)
                (if (< step 12) (disp-set-bl (* settings-bl-bright (/ (+ step 1) 12.0))))
                (sleep 0.025)
        })
        (sleep 0.7)
        (disp-clear color-bg)
        (free frame)
        (free imgbuf)
        (loopforeach piece pieces (free piece))
        (setq splash-active nil)
        (setq view-force-static true)
        (setq view-force-pages true)
})

(defun main () {
        (def dm-pool (dm-create 25600))

        (set-print-prefix "DISP-")

        (def init-complete nil)
        (def rx-cnt-can 0)

        (if (eq (car (trap {
                            (settings-load)
                            (settings-build)
                            (colors-build)
                })) 'exit-error) {
                (print "Settings failed to load, using defaults")

                (trap {
                        (restore-settings)
                        (settings-load)
                        (settings-build)
                        (colors-build)
                })
        })

        (settings-apply-units)

        (disp-set-bl 0)
        (disp-reset)
        (disp-orientation 3)
        (disp-clear color-bg)

        (if settings-splash (trap (show-splash)))
        (setq splash-active nil)
        (disp-set-bl settings-bl-bright)

        (if config-code-server (start-code-server))

        (event-register-handler (spawn event-handler))
        (event-enable 'event-can-sid)

        (loopwhile-thd ("Stats" 200) t {
                (print "Starting stats-thread")

                (match (trap (stats-thread))
                    ((exit-ok (? a)) (print "Stats-thread exit"))
                    (_ (print "Stats-thread crashed"))
                )

                (sleep 5.0)
        })

        (loopwhile-thd ("Input" 200) t {
                (print "Starting Input-thread")

                (match (trap (input-thread))
                    ((exit-ok (? a)) (print "Input-thread exit"))
                    (_ (print "Input-thread crashed"))
                )

                (sleep 5.0)
        })

        (loopwhile-thd ("CommTX" 200) t {
                (print "Starting CommTX-thread")

                (match (trap (comm-tx-thread))
                    ((exit-ok (? a)) (print "CommTX-thread exit"))
                    (_ (print "CommTX-thread crashed"))
                )

                (sleep 5.0)
        })

        (loopwhile-thd ("Dashboard" 320) t {
                (match (trap (dashboard-thread))
                    ((exit-ok (? a)) (print "Dashboard thread exited"))
                    (_ (print "Dashboard thread crashed"))
                )
                (sleep 1.0)
        })

        (loopwhile-thd ("Standalone" 200) t {
                (print "Starting Standalone-thread")

                (match (trap (standalone-thread))
                    ((exit-ok (? a)) (print "Standalone-thread exit"))
                    (_ (print "Standalone-thread crashed"))
                )

                (sleep 5.0)
        })

        (loopwhile-thd ("Controller" 260) t {
                (match (trap (controller-thread))
                    ((exit-error (? error)) (print (list "Controller thread" error)))
                    (_ nil))
                (sleep 1.0)
        })

        (loopwhile-thd ("Worker" 150) t {
                (if settings-redraw (trap (settings-apply-visual)))
                (if battery-a-charging (mode-set 1))
                (if kickstand-down (mode-set 1))
                (sleep 0.1)
        })

        (def init-complete true)



})

@const-end

(image-save)
(main)

