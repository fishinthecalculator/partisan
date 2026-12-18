;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:export (&partisan-error
            make-partisan-error
            partisan-error?

            &exception-with-source
            make-exception-with-source
            exception-with-source?
            exception-source

            &exception-with-field-name
            make-exception-with-field-name
            exception-with-field-name?
            exception-field-name
            exception-with-field-name-error

            &unreadable-device
            make-unreadable-device
            unreadable-device?
            unreadable-device-device
            unreadable-device-error))

(define-exception-type &partisan-error &error
  make-partisan-error partisan-error?)

;;; SOURCE is a source-properties alist of the shape
;;; @code{((filename . "/name/of/file") (line . 1234) (column . 5678))} or @code{#f}

(define-exception-type &exception-with-source &partisan-error
  make-exception-with-source exception-with-source?
  (source exception-source))

;;; FIELD-NAME is the schema field symbol the value was rejected for.

(define-exception-type &exception-with-field-name &partisan-error
  make-exception-with-field-name exception-with-field-name?
  (field-name exception-field-name))

(define (exception-with-field-name-error exception field-name)
  "Return EXCEPTION extended with an @code{&exception-with-field-name}
naming FIELD-NAME.  EXCEPTION already carries its message and origin."
  (make-exception exception
                  (make-exception-with-field-name field-name)))

;;; DEVICE is the file name of a device or file the process may not read.

(define-exception-type &unreadable-device &partisan-error
  make-unreadable-device unreadable-device?
  (device unreadable-device-device))

(define (unreadable-device-error device)
  "Return an @code{&unreadable-device} exception for DEVICE, a device the
current process can't read."
  (make-exception
   (make-unreadable-device device)
   (make-exception-with-message
    (format #f "can't read ~a: run as root, or as a user that can read it"
            device))
   (make-exception-with-origin 'partisan)))
