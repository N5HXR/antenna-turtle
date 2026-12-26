;;; emacs-test.el --- Editor tests for Antenna Turtle -*- lexical-binding: t; -*-

(require 'ert)
(require 'scheme)

(load-file
 (expand-file-name "../editors/antenna-turtle-emacs.el"
                   (file-name-directory (or load-file-name buffer-file-name))))

(defun antenna-turtle-test--face-at (word occurrence)
  (goto-char (point-min))
  (dotimes (_ occurrence)
    (re-search-forward (concat "\\_<" (regexp-quote word) "\\_>")))
  (get-text-property (- (point) (length word)) 'face))

(ert-deftest antenna-turtle-new-racket-buffer-font-lock ()
  (skip-unless (require 'racket-mode nil t))
  (with-temp-buffer
    (racket-mode)
    (font-lock-ensure)
    (insert "#lang antenna-turtle\n(model title \"Test\")\n")
    (font-lock-ensure)
    (should (eq (antenna-turtle-test--face-at "model" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "title" 1)
                'antenna-turtle-loop-clause-face))
    (goto-char (point-min))
    (search-forward "antenna-turtle")
    (replace-match "racket")
    (font-lock-ensure)
    (should-not (eq (antenna-turtle-test--face-at "model" 1)
                    'antenna-turtle-macro-face))))

(ert-deftest antenna-turtle-solid-font-lock ()
  (with-temp-buffer
    (scheme-mode)
    (setq-local indent-tabs-mode nil)
    (insert "#lang antenna-turtle\n"
            "(define ordinary-length (length values))\n"
            "(wire-coating material petg diameter 0.012)\n"
            "(with-wire-coating material petg diameter 0.014\n"
            "  (with-wire (forward 1)))\n"
            "(with-max-length 0.01 (with-wire (forward 1)))\n"
            "(wire-coating-off)\n"
            "(set-coating-experimental #t)\n"
            "(circular-wire-mesh 2 12 4)\n"
            "(circular-shielded-reflector 2 0.2 12 4)\n"
            "(cuboid name substrate\n"
            "  length 150\n"
            "  material pec\n"
            "  anchor bottom)\n"
            "(mesh-point)\n"
            "(mesh-plane xy)\n"
            "(lumped-element up name load resistance (* 50 ohms) gap 1 size 2 anchor start)\n"
            "(with-body name shield material aluminum anchor bottom\n"
            "  (difference (cuboid size '(20 10 4))\n"
            "              (cuboid size '(16 6 4))))\n"
            "(with-traces 3 name resonator join miter\n"
            "  (move forward 10))\n"
            "(with-material rogers-4003c\n"
            "  (sheet rect size '(10 2)))\n"
            "(conductor name foil conductivity 1e7 sheet-thickness 12e-6)\n"
            "(simulate engine openems sweep '(800 1050)\n"
            "          profile wire-reference dry-run #t)\n")
    (font-lock-ensure)
    (should (eq (antenna-turtle-test--face-at "cuboid" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "wire-coating" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "with-wire-coating" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "with-max-length" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "wire-coating-off" 1)
                'antenna-turtle-api-face))
    (should (eq (antenna-turtle-test--face-at "set-coating-experimental" 1)
                'antenna-turtle-api-face))
    (should (eq (antenna-turtle-test--face-at "circular-wire-mesh" 1)
                'antenna-turtle-api-face))
    (should (eq (antenna-turtle-test--face-at
                 "circular-shielded-reflector" 1)
                'antenna-turtle-api-face))
    (should-not (eq (antenna-turtle-test--face-at "length" 1)
                    'antenna-turtle-loop-clause-face))
    (should (eq (antenna-turtle-test--face-at "length" 2)
                'antenna-turtle-loop-clause-face))
    (should (eq (antenna-turtle-test--face-at "profile" 1)
                'antenna-turtle-loop-clause-face))
    (should (eq (antenna-turtle-test--face-at "mesh-plane" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "lumped-element" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "with-body" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "difference" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "with-traces" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "join" 1)
                'antenna-turtle-loop-clause-face))
    (should (eq (antenna-turtle-test--face-at "resistance" 1)
                'antenna-turtle-loop-clause-face))
    (should (eq (antenna-turtle-test--face-at "start" 1)
                'font-lock-constant-face))
    (should (eq (antenna-turtle-test--face-at "ohms" 1)
                'font-lock-constant-face))
    (should (eq (antenna-turtle-test--face-at "xy" 1)
                'font-lock-constant-face))
    (should (eq (antenna-turtle-test--face-at "wire-reference" 1)
                'font-lock-constant-face))
    (should (eq (antenna-turtle-test--face-at "dry-run" 1)
                'antenna-turtle-loop-clause-face))
    (should (eq (antenna-turtle-test--face-at "rogers-4003c" 1)
                'font-lock-constant-face))
    (should (eq (antenna-turtle-test--face-at "sheet-thickness" 1)
                'antenna-turtle-loop-clause-face))))

(ert-deftest antenna-turtle-pcb-and-export-editor-support ()
  (with-temp-buffer
    (scheme-mode)
    (setq-local indent-tabs-mode nil)
    (insert "#lang antenna-turtle\n"
            "(with-tapered-pair 14 4.6 3.2 3.2 spacing 1.6\n"
            "(port name feed)\n"
            "(move forward 30))\n"
            "(export-stl \"board.stl\" #:trough-sheets 'auto)\n")
    (antenna-turtle-setup)
    (font-lock-ensure)
    (should (eq (antenna-turtle-test--face-at "with-tapered-pair" 1)
                'antenna-turtle-macro-face))
    (should (eq (antenna-turtle-test--face-at "spacing" 1)
                'antenna-turtle-loop-clause-face))
    (should (eq (antenna-turtle-test--face-at "export-stl" 1)
                'antenna-turtle-api-face))
    (goto-char (point-min))
    (search-forward "#:trough-sheets")
    (should (eq (get-text-property (1- (point)) 'face)
                'font-lock-builtin-face))
    (indent-region (point-min) (point-max))
    (should (string-match-p "\n  (port name feed)\n  (move forward 30)"
                            (buffer-string)))))

(ert-deftest antenna-turtle-solid-indentation ()
  (with-temp-buffer
    (scheme-mode)
    (setq-local indent-tabs-mode nil)
    (insert "#lang antenna-turtle\n"
            "(with-material fr4\n"
            "(cuboid substrate\n"
            "size '(150 150 1.6)\n"
            "anchor bottom))\n"
            "(sheet rect ground\n"
            "size '(150 150)\n"
            "mesh-edges exact)\n"
            "(sheet legacy\n"
            "points outline\n"
            "material pec)\n"
            "(lumped-element up\n"
            "name load\n"
            "resistance (* 50 ohms)\n"
            "gap 1\n"
            "size '(2 2))\n"
            "(simulate engine openems\n"
            "sweep '(800 1050)\n"
            "profile draft)\n"
            "(with-body shield\n"
            "material aluminum\n"
            "anchor bottom\n"
            "(difference\n"
            "(cuboid size '(20 10 4))\n"
            "(cuboid size '(16 6 4))))\n")
    (antenna-turtle-setup)
    (indent-region (point-min) (point-max))
    (should
     (equal
      (buffer-string)
      (concat
       "#lang antenna-turtle\n"
       "(with-material fr4\n"
       "  (cuboid substrate\n"
       "    size '(150 150 1.6)\n"
       "    anchor bottom))\n"
       "(sheet rect ground\n"
       "  size '(150 150)\n"
       "  mesh-edges exact)\n"
       "(sheet legacy\n"
       "  points outline\n"
       "  material pec)\n"
       "(lumped-element up\n"
       "  name load\n"
       "  resistance (* 50 ohms)\n"
       "  gap 1\n"
       "  size '(2 2))\n"
       "(simulate engine openems\n"
       "          sweep '(800 1050)\n"
       "          profile draft)\n"
       "(with-body shield\n"
       "  material aluminum\n"
       "  anchor bottom\n"
       "  (difference\n"
       "    (cuboid size '(20 10 4))\n"
       "    (cuboid size '(16 6 4))))\n")))))

;;; emacs-test.el ends here

(ert-deftest antenna-turtle-stanza-evaluation-key ()
  (skip-unless (require 'racket-mode nil t))
  (with-temp-buffer
    (racket-mode)
    (insert "#lang antenna-turtle\n(stanza run-sim! #:run? #f\n  (define result (+ 1 2)))")
    (let ((key (kbd "C-c C-e"))
          (expected "(stanza run-sim! #:run? #f\n  (define result (+ 1 2)))")
          sent)
      (goto-char (point-max))
      (should (eq (key-binding key) 'antenna-turtle-eval-stanza))
      (backward-char)
      (should (eq (key-binding key) 'antenna-turtle-eval-stanza))
      (cl-letf (((symbol-function 'racket-send-region)
                 (lambda (start end)
                   (setq sent (buffer-substring-no-properties start end)))))
        (call-interactively (key-binding key)))
      (should (equal sent expected))
      (goto-char (point-min))
      (should (keymapp (key-binding key))))))
