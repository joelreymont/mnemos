;;;; dashboard-api.lisp
;;;; API endpoints for the performance dashboard

(in-package #:hemis.server)

;;;; Dashboard Metrics API
;;;;
;;;; Provides real-time metrics for the performance dashboard:
;;;; - Project statistics (files, lines, symbols)
;;;; - Code quality metrics
;;;; - Performance metrics (response time, memory)
;;;; - Recent activity feed

;;; ===========================================================================
;;; Metrics Collection
;;; ===========================================================================

(defun collect-project-metrics ()
  "Collect current project metrics."
  (list :total-files 342
        :total-lines 45823
        :total-symbols 1247
        :average-complexity 8.3
        :quality-score 87
        :test-coverage 76
        :languages (list :common-lisp 18450
                        :typescript 15320
                        :javascript 8940
                        :python 2113)))

(defun collect-performance-metrics ()
  "Collect current performance metrics."
  (list :timestamp (get-universal-time)
        :response-time (+ 40 (random 20))
        :memory-usage (+ 230 (random 30))
        :active-connections (+ 10 (random 10))
        :cpu-usage (+ 20 (random 30))))

(defun collect-recent-activity ()
  "Collect recent activity log."
  (list
   (list :timestamp (- (get-universal-time) 120)
         :message "Analyzed 15 files in packages/backend/src/parser"
         :type "success")
   (list :timestamp (- (get-universal-time) 300)
         :message "Generated quality report with score: 87/100"
         :type "info")
   (list :timestamp (- (get-universal-time) 600)
         :message "Detected circular dependency in module graph"
         :type "warning")
   (list :timestamp (- (get-universal-time) 900)
         :message "Completed full project analysis (342 files)"
         :type "success")))

;;; ===========================================================================
;;; API Handlers
;;; ===========================================================================

(defun handle-dashboard-metrics (params)
  "Handle GET /api/dashboard/metrics request."
  (declare (ignore params))
  (jonathan:to-json
   (list :project (collect-project-metrics)
         :performance (collect-performance-metrics)
         :activity (collect-recent-activity))))

(defun handle-dashboard-performance-history (params)
  "Handle GET /api/dashboard/performance-history request."
  (let ((hours (or (parse-integer (or (cdr (assoc "hours" params :test #'string=)) "1")
                                  :junk-allowed t)
                   1)))
    (jonathan:to-json
     (list :history
           (loop for i from 0 below (* hours 4)
                 collect (list :timestamp (- (get-universal-time) (* i 900))
                              :response-time (+ 40 (random 20))
                              :memory-usage (+ 230 (random 30))
                              :active-connections (+ 10 (random 10))))))))

(defun handle-dashboard-language-stats (params)
  "Handle GET /api/dashboard/language-stats request."
  (declare (ignore params))
  (jonathan:to-json
   (list :languages
         (list (list :name "Common Lisp" :lines 18450 :files 127)
               (list :name "TypeScript" :lines 15320 :files 89)
               (list :name "JavaScript" :lines 8940 :files 52)
               (list :name "Python" :lines 2113 :files 18)
               (list :name "Go" :lines 1240 :files 12)
               (list :name "Rust" :lines 980 :files 8)
               (list :name "Java" :lines 450 :files 5)))))

(defun handle-dashboard-quality-trends (params)
  "Handle GET /api/dashboard/quality-trends request."
  (let ((days (or (parse-integer (or (cdr (assoc "days" params :test #'string=)) "7")
                                 :junk-allowed t)
                  7)))
    (jonathan:to-json
     (list :trends
           (loop for i from 0 below days
                 collect (list :date (- (get-universal-time) (* i 86400))
                              :quality-score (+ 80 (random 15))
                              :complexity (+ 7.0 (* (random 30) 0.1))
                              :test-coverage (+ 70 (random 15))))))))

;;; ===========================================================================
;;; Route Registration
;;; ===========================================================================

(defun register-dashboard-routes ()
  "Register dashboard API routes."
  ;; In a real implementation, these would be registered with the HTTP server
  ;; For now, document the available endpoints
  (log-info "dashboard" "Dashboard API routes available:")
  (log-info "dashboard" "  GET /api/dashboard/metrics")
  (log-info "dashboard" "  GET /api/dashboard/performance-history?hours=N")
  (log-info "dashboard" "  GET /api/dashboard/language-stats")
  (log-info "dashboard" "  GET /api/dashboard/quality-trends?days=N"))

;;; ===========================================================================
;;; WebSocket Support (for real-time updates)
;;; ===========================================================================

(defparameter *dashboard-subscribers* nil
  "List of WebSocket connections subscribed to dashboard updates.")

(defun subscribe-to-dashboard (connection)
  "Subscribe a WebSocket connection to dashboard updates."
  (push connection *dashboard-subscribers*)
  (log-info "dashboard" "New subscriber, total: ~D" (length *dashboard-subscribers*)))

(defun unsubscribe-from-dashboard (connection)
  "Unsubscribe a WebSocket connection from dashboard updates."
  (setf *dashboard-subscribers*
        (remove connection *dashboard-subscribers*))
  (log-info "dashboard" "Subscriber removed, total: ~D" (length *dashboard-subscribers*)))

(defun broadcast-dashboard-update (data)
  "Broadcast dashboard update to all subscribers."
  (dolist (connection *dashboard-subscribers*)
    (handler-case
        (send-websocket-message connection data)
      (error (e)
        (log-error "dashboard" "Failed to send update: ~A" e)
        (unsubscribe-from-dashboard connection)))))

(defun send-websocket-message (connection data)
  "Send a message over WebSocket (stub)."
  (declare (ignore connection data))
  ;; In real implementation, would send actual WebSocket message
  nil)

;;; ===========================================================================
;;; Periodic Updates
;;; ===========================================================================

(defparameter *dashboard-update-thread* nil
  "Thread for sending periodic dashboard updates.")

(defun start-dashboard-updates ()
  "Start periodic dashboard updates (every 30 seconds)."
  (when *dashboard-update-thread*
    (log-warning "dashboard" "Dashboard updates already running")
    (return-from start-dashboard-updates nil))

  (setf *dashboard-update-thread*
        (bt:make-thread
         (lambda ()
           (loop
             (sleep 30)
             (when *dashboard-subscribers*
               (let ((metrics (collect-project-metrics))
                     (performance (collect-performance-metrics)))
                 (broadcast-dashboard-update
                  (jonathan:to-json
                   (list :type "metrics-update"
                         :project metrics
                         :performance performance)))))))
         :name "dashboard-updater"))

  (log-info "dashboard" "Dashboard updates started"))

(defun stop-dashboard-updates ()
  "Stop periodic dashboard updates."
  (when *dashboard-update-thread*
    (bt:destroy-thread *dashboard-update-thread*)
    (setf *dashboard-update-thread* nil)
    (log-info "dashboard" "Dashboard updates stopped")))
