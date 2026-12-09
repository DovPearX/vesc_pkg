(def color-bg 0x000000)
(def color-labs-accent 0xFF742E)
(def color-accent color-labs-accent)
(def color-text 0xfbfcfc)
(def color-custom-accent color-labs-accent)
(def color-custom-text 0xfbfcfc)
(def color-custom-bg 0x080809)
(def color-theme 1)
(def theme-names '("Custom" "VESC"))
(def color-surface 0x111111)
(def color-track 0x292929)
(def color-border 0x454545)
(def color-regen 0x43DDB5)
(def color-drive 0xFF742E)
(def color-battery-low 0xFF6055)
(def color-battery-mid 0xFFD34D)
(def color-battery-high 0x62DB74)
(def colors-muted-aa nil)
(def colors-accent-aa nil)
(def energy-palettes nil)
(def colors-shadow-aa '(0 0x151515 0x090909 0x090909))
(def colors-map nil)

(def settings-slot-cols (list 0xfbfcfc 0xfbfcfc 0xfbfcfc 0xfbfcfc))

(def colors-theme-2 nil)
(def colors-speed nil)
(def colors-charging nil)
(def colors-vesc nil)
(def colors-red-icon nil)
(def colors-green-icon nil)
(def colors-blue-icon nil)
(def colors-hidden nil)
(def colors-dim-icon nil)
(def colors-white-icon nil)
(def colors-purple-icon nil)
(def colors-text-aa nil)
(def colors-slots nil)
(def colors-warn nil)
(def colors-crit nil)
(def colors-ok nil)
(def colors-ok-2 nil)
(def colors-warn-2 nil)
(def colors-crit-2 nil)
(def colors-text-sel-aa nil)
(def colors-white-aa nil)

@const-start

(defun colors-make-aa (color1 color2 num) {
        (var colors (range num))

        (looprange i 0 num {
                (setix colors i (color-mix color1 color2 (/ (to-float i) (- num 1))))
        })

        colors
})

(defun colors-shade (c f) (color-mix 0x000000 c f))

(defun battery-soc-percent () (to-i (clamp (round (* stats-battery-soc 100.0)) 0 100)))

(defun battery-soc-color (percent)
    (if (<= percent 48)
        (color-mix color-battery-low color-battery-mid (map-range-01 percent 18 48))
        (color-mix color-battery-mid color-battery-high (map-range-01 percent 48 82))))

(defun battery-soc-palette (percent) (colors-make-aa color-bg (battery-soc-color percent) 4))

(defun colors-build () {
        (setq color-bg (if (= color-theme 0) color-custom-bg 0x080809))
        (setq color-accent (if (= color-theme 0) color-custom-accent color-labs-accent))
        (setq color-text (if (= color-theme 0) color-custom-text 0xFBFCFC))
        (setq color-surface (color-mix color-bg color-text 0.07))
        (setq color-track (color-mix color-bg color-text 0.16))
        (setq color-border (color-mix color-bg color-text 0.27))
        (setq colors-muted-aa (colors-make-aa color-bg (color-mix color-bg color-text 0.84) 4))
        (setq colors-accent-aa (colors-make-aa color-bg color-accent 4))
        (setq energy-palettes (list (colors-make-aa color-bg color-drive 4)
            (colors-make-aa color-bg color-regen 4)))
        (setq colors-map (list (color-mix color-bg color-accent 0.06)
            (color-mix color-bg color-accent 0.15)
            (color-mix color-bg color-accent 0.60) (color-mix color-bg color-text 0.34)))
        (setq colors-theme-2 (colors-make-aa color-bg color-accent 2))
        (setq colors-speed
            (list color-bg (colors-shade color-accent 0.55) color-accent color-text))
        (setq colors-charging
            (list color-bg 0x00C321 color-accent color-text))

        (setq colors-vesc (colors-make-aa color-bg 0xF05A22 4))
        (setq colors-red-icon (colors-make-aa color-bg 0xff0303 4))
        (setq colors-green-icon (colors-make-aa color-bg (color-make 0.0 0.9 0.0) 4))
        (setq colors-blue-icon (colors-make-aa color-bg 0x1d00e8 4))

        (setq colors-hidden (colors-make-aa color-bg color-bg 4))

        (setq colors-dim-icon (colors-make-aa color-bg (color-mix color-bg color-text 0.25) 4))
        (setq colors-white-icon (colors-make-aa color-bg color-text 4))
        (setq colors-purple-icon (colors-make-aa color-bg 0x9f20f1 4))

        (setq colors-text-aa (colors-make-aa color-bg color-text 4))

        (setq colors-ok (colors-make-aa color-bg 0x00C321 4))
        (setq colors-warn (colors-make-aa color-bg 0xFFD400 4))
        (setq colors-crit (colors-make-aa color-bg 0xFF3030 4))

        (setq colors-ok-2 (colors-make-aa color-bg 0x00C321 2))
        (setq colors-warn-2 (colors-make-aa color-bg 0xFFD400 2))
        (setq colors-crit-2 (colors-make-aa color-bg 0xFF3030 2))
        (setq colors-slots (map (fn (c) (colors-make-aa color-bg
            (if (and (!= color-theme 0) (= c 0xfbfcfc)) color-text c) 4)) settings-slot-cols))
        (setq colors-text-sel-aa colors-accent-aa)
        (setq colors-white-aa (colors-make-aa color-bg color-text 4))
})

(if (eq (car (trap (colors-build))) 'exit-error)
    (print "colors-build failed"))

@const-end
