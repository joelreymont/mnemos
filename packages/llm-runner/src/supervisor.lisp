;;;; supervisor.lisp
;;;; Process management for LLM runners (Ollama, llama-server, etc.)

(in-package :hemis.llm)

;;; ----------------------------------------------------------------------------
;;; Supervisor Structure
;;; ----------------------------------------------------------------------------

(defstruct (llm-supervisor (:constructor %make-llm-supervisor))
  "Manages an LLM runner process."
  (runner-type :ollama :type keyword)      ; :ollama, :llama-server, :mlx
  (process nil)                             ; UIOP process handle
  (base-url "http://localhost:11434" :type string)
  (model-path nil :type (or null string))  ; For llama-server
  (port 11434 :type integer)
  (config nil :type list))                  ; Additional config as plist

(defun make-llm-supervisor (&key (runner-type :ollama)
                                  (base-url nil)
                                  (model-path nil)
                                  (port nil)
                                  (config nil))
  "Create a new LLM supervisor.
   RUNNER-TYPE: :ollama, :llama-server, or :mlx
   BASE-URL: Override default URL
   MODEL-PATH: Path to model file (for llama-server)
   PORT: Override default port
   CONFIG: Additional configuration plist"
  (let ((actual-port (or port (default-port-for-runner runner-type)))
        (actual-url (or base-url (format nil "http://localhost:~A"
                                         (or port (default-port-for-runner runner-type))))))
    (%make-llm-supervisor :runner-type runner-type
                          :base-url actual-url
                          :model-path model-path
                          :port actual-port
                          :config config)))

;;; ----------------------------------------------------------------------------
;;; Runner Configuration
;;; ----------------------------------------------------------------------------

(defun default-port-for-runner (runner-type)
  "Get default port for a runner type."
  (case runner-type
    (:ollama 11434)
    (:llama-server 8080)
    (:mlx 8080)
    (otherwise 8080)))

(defun build-command-line (supervisor)
  "Build command line for starting the LLM runner.
   Returns a list of command and arguments."
  (case (llm-supervisor-runner-type supervisor)
    (:ollama
     (list "ollama" "serve"))

    (:llama-server
     (let ((model-path (llm-supervisor-model-path supervisor))
           (port (llm-supervisor-port supervisor)))
       (unless model-path
         (error 'llm-error :message "llama-server requires model-path"))
       (list "llama-server"
             "-m" model-path
             "--port" (format nil "~A" port))))

    (:mlx
     (let ((model-path (llm-supervisor-model-path supervisor))
           (port (llm-supervisor-port supervisor)))
       ;; MLX server command (placeholder - adjust based on actual MLX server)
       (list "mlx-server"
             "--model" (or model-path "mlx-community/Qwen2.5-Coder-7B-Instruct-4bit")
             "--port" (format nil "~A" port))))

    (otherwise
     (error 'llm-error
            :message (format nil "Unknown runner type: ~A"
                             (llm-supervisor-runner-type supervisor))))))

;;; ----------------------------------------------------------------------------
;;; Process Management
;;; ----------------------------------------------------------------------------

(defun start-llm-process (supervisor)
  "Start the LLM runner process.
   Returns T if started successfully."
  (when (llm-process-alive-p supervisor)
    (format t "LLM process already running~%")
    (return-from start-llm-process t))

  (let* ((cmd-line (build-command-line supervisor))
         (program (first cmd-line))
         (args (rest cmd-line)))

    (format t "Starting LLM runner: ~A ~{~A ~}~%" program args)

    (handler-case
        (let ((process (uiop:launch-program
                        cmd-line
                        :output :interactive
                        :error-output :interactive
                        :input :stream)))
          (setf (llm-supervisor-process supervisor) process)

          ;; Wait a bit for process to start
          (sleep 2)

          ;; Verify it's still running
          (if (uiop:process-alive-p process)
              (progn
                (format t "LLM runner started successfully~%")
                t)
              (progn
                (format t "LLM runner failed to start~%")
                nil)))
      (error (e)
        (format t "Error starting LLM runner: ~A~%" e)
        nil))))

(defun stop-llm-process (supervisor)
  "Stop the LLM runner process.
   Returns T if stopped successfully."
  (let ((process (llm-supervisor-process supervisor)))
    (unless process
      (format t "No LLM process to stop~%")
      (return-from stop-llm-process t))

    (when (uiop:process-alive-p process)
      (format t "Stopping LLM runner...~%")
      (uiop:terminate-process process :urgent t)

      ;; Wait for process to stop (max 5 seconds)
      (dotimes (i 10)
        (unless (uiop:process-alive-p process)
          (format t "LLM runner stopped~%")
          (setf (llm-supervisor-process supervisor) nil)
          (return-from stop-llm-process t))
        (sleep 0.5))

      ;; Force kill if still alive
      (when (uiop:process-alive-p process)
        (format t "Force killing LLM runner~%")
        (uiop:terminate-process process :urgent t :kill t)
        (setf (llm-supervisor-process supervisor) nil)))

    t))

(defun llm-process-alive-p (supervisor)
  "Check if the LLM process is alive.
   Returns T if running, NIL otherwise."
  (let ((process (llm-supervisor-process supervisor)))
    (and process (uiop:process-alive-p process))))

(defun restart-llm-process (supervisor)
  "Restart the LLM runner process.
   Useful for recovery from failures."
  (format t "Restarting LLM runner...~%")
  (stop-llm-process supervisor)
  (sleep 1)
  (start-llm-process supervisor))

;;; ----------------------------------------------------------------------------
;;; Health Monitoring
;;; ----------------------------------------------------------------------------

(defun check-llm-health (supervisor)
  "Check if the LLM server is healthy and responsive.
   Returns T if healthy, NIL otherwise."
  (unless (llm-process-alive-p supervisor)
    (return-from check-llm-health nil))

  ;; Create a temporary client to check health
  (let ((client (make-llm-client :base-url (llm-supervisor-base-url supervisor))))
    (handler-case
        (progn
          ;; Try to connect to the server
          (check-llm-health client)
          t)
      (error ()
        nil))))

(defun monitor-llm-health (supervisor interval callback)
  "Monitor LLM health at regular intervals.
   INTERVAL is in seconds.
   CALLBACK is called with (is-healthy-p) result.

   This is a simple synchronous monitor - for production use,
   consider using a background thread."
  (loop
    (let ((healthy (check-llm-health supervisor)))
      (funcall callback healthy)
      (unless healthy
        (format t "LLM unhealthy, attempting restart...~%")
        (restart-llm-process supervisor)))
    (sleep interval)))

;;; ----------------------------------------------------------------------------
;;; Supervisor Lifecycle Helpers
;;; ----------------------------------------------------------------------------

(defmacro with-llm-supervisor ((var &rest supervisor-args) &body body)
  "Macro to automatically manage LLM supervisor lifecycle.
   Starts the process, executes body, then stops on exit."
  `(let ((,var (make-llm-supervisor ,@supervisor-args)))
     (unwind-protect
          (progn
            (start-llm-process ,var)
            ,@body)
       (stop-llm-process ,var))))

;;; Usage example:
;;; (with-llm-supervisor (sup :runner-type :ollama)
;;;   (let ((client (make-llm-client :base-url (llm-supervisor-base-url sup))))
;;;     (chat-completion client messages)))
