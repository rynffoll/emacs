;;; dothttp-grpc.el --- gRPC support for dothttp  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;;; Commentary:

;; gRPC backend for dothttp using grpcurl and grpcui.
;; Use `# @plaintext' directive to connect without TLS.
;;
;; Load this extension to enable GRPC method support:
;;   (require 'dothttp-grpc)

;;; Code:

(require 'dothttp)


;;; Customization

(defcustom dothttp-grpcurl-executable "grpcurl"
  "Name of the grpcurl program."
  :group 'dothttp
  :type 'string)

(defcustom dothttp-grpcui-executable "grpcui"
  "Name of the grpcui program."
  :group 'dothttp
  :type 'string)


;;; Command Builder

(defun dothttp-grpc--parse-url (url)
  "Return gRPC URL as (HOST-PORT . SERVICE/METHOD)."
  (if (string-match "\\`\\([^/]+\\)/\\(.*\\)\\'" url)
      (cons (match-string 1 url) (match-string 2 url))
    (cons url nil)))

(defun dothttp-grpc--base-args (req)
  "Return the common grpcurl and grpcui arguments for REQ.
The value is (ARGS HOST-PORT SERVICE-METHOD)."
  (pcase-let* ((`(,host-port . ,service-method)
                (dothttp-grpc--parse-url (plist-get req :url)))
               (meta (plist-get req :meta))
               (proto (alist-get 'proto meta)))
    (list `(,@(and (alist-get 'plaintext meta) '("-plaintext"))
            ,@(and proto
                   (list "-import-path" (or (file-name-directory proto) ".")
                         "-proto" (file-name-nondirectory proto))))
          host-port service-method)))

(defun dothttp-grpc--build-args (req)
  "Return the grpcurl arguments for resolved request REQ."
  (pcase-let* ((`(,base-args ,host-port ,service-method)
                (dothttp-grpc--base-args req))
               (action (alist-get 'action (plist-get req :meta))))
    (if (member action '("list" "describe"))
        `(,@base-args ,host-port ,action
                      ,@(and service-method (not (string-empty-p service-method))
                             (list service-method)))
      `(,@base-args
        ,@(dothttp--header-args (plist-get req :headers))
        "-d" ,(or (plist-get req :body) "{}") ,host-port
        ,@(and service-method (list service-method))))))


;;; Interactive Commands

;;;###autoload
(defun dothttp-open-grpcui ()
  "Launch grpcui for the gRPC service at point.
Killing the buffer stops it."
  (interactive)
  (unless (executable-find dothttp-grpcui-executable)
    (user-error "Executable not found: %s" dothttp-grpcui-executable))
  (pcase-let* ((req (dothttp--resolve-request (dothttp--parse-request-at-point)))
               (`(,base-args ,host-port ,_service) (dothttp-grpc--base-args req))
               (output ""))
    (message "dothttp: launching grpcui for %s..." host-port)
    (make-process
     :name "dothttp-grpcui"
     :buffer (current-buffer)
     :noquery t
     :command `(,dothttp-grpcui-executable ,@base-args ,host-port)
     :filter
     (lambda (proc chunk)
       (setq output (concat output chunk))
       (when (string-match "\\(https?://[^ \n]+\\)[ \n]" output)
         (set-process-filter proc #'ignore)
         (browse-url (match-string 1 output))))
     :sentinel
     (lambda (proc _event)
       (when (and (eq (process-status proc) 'exit)
                  (not (zerop (process-exit-status proc))))
         (message "dothttp: grpcui exited with code %d"
                  (process-exit-status proc)))))))


;;; Registration

(add-to-list 'dothttp-methods "GRPC")
(dothttp-rebuild-font-lock)

(setf (alist-get "GRPC" dothttp-backend-alist nil nil #'string=)
      (list :executable 'dothttp-grpcurl-executable
            :build-args #'dothttp-grpc--build-args
            :raw-response t))

(keymap-set dothttp-mode-map "C-c C-o" #'dothttp-open-grpcui)

(provide 'dothttp-grpc)
;;; dothttp-grpc.el ends here
