;; -*- lexical-binding: t; -*-

(require 'rau)
(require 'server)

(let ((appender
         (lgr-set-layout
          (lgr-appender-journald)
          (lgr-layout-format
           :format "%g %m"))))
    (let ((lgr (lgr-get-logger "rau-test")))
      (lgr-add-appender lgr appender)
      (lgr-set-threshold lgr lgr-level-trace)
      ))

(setopt rau-backend-init-file
        (expand-file-name "rau-be-init.el" (file-name-directory load-file-name)))

(setq server-name "rau-test")
(server-start)
(rau-enable)
