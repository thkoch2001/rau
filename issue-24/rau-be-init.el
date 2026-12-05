;; -*- lexical-binding: t; -*-
(let ((appender
         (lgr-set-layout
          (lgr-appender-journald)
          (lgr-layout-format
           :format "%g %m"))))
    (let ((lgr (lgr-get-logger "ewc-test")))
      (lgr-add-appender lgr appender)
      (lgr-set-threshold lgr lgr-level-warn))
    (let ((lgr (lgr-get-logger "rau-be-test")))
      (lgr-add-appender lgr appender)
      (lgr-set-threshold lgr lgr-level-warn)
      ))
