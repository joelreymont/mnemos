;;;; test-app.lisp
;;;; Simple test application for the Lauri framework
;;;;
;;;; This creates a window with a webview and tests the JavaScript <-> Lisp bridge

(require :asdf)
(asdf:load-system :lauri)

(in-package :lauri)

;;; Test HTML page
(defparameter *test-html*
  "<!DOCTYPE html>
<html>
<head>
    <meta charset=\"UTF-8\">
    <title>Lauri Test App</title>
    <style>
        body {
            font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
            padding: 40px;
            max-width: 600px;
            margin: 0 auto;
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: white;
            min-height: 100vh;
        }
        h1 {
            text-align: center;
            margin-bottom: 30px;
        }
        .card {
            background: rgba(255, 255, 255, 0.1);
            border-radius: 12px;
            padding: 24px;
            margin: 20px 0;
            backdrop-filter: blur(10px);
        }
        button {
            background: white;
            color: #667eea;
            border: none;
            padding: 12px 24px;
            border-radius: 8px;
            font-size: 16px;
            font-weight: 600;
            cursor: pointer;
            width: 100%;
            margin: 10px 0;
            transition: transform 0.2s;
        }
        button:hover {
            transform: scale(1.05);
        }
        button:active {
            transform: scale(0.95);
        }
        #output {
            background: rgba(0, 0, 0, 0.3);
            padding: 16px;
            border-radius: 8px;
            min-height: 100px;
            font-family: 'Monaco', 'Courier New', monospace;
            font-size: 14px;
        }
        .success { color: #4ade80; }
        .error { color: #f87171; }
        .info { color: #60a5fa; }
    </style>
</head>
<body>
    <h1>🚀 Lauri Framework Test</h1>

    <div class=\"card\">
        <h2>JavaScript Bridge Test</h2>
        <button onclick=\"testPing()\">Test Ping</button>
        <button onclick=\"testGreet()\">Test Greet</button>
        <button onclick=\"testEcho()\">Test Echo</button>
        <button onclick=\"testError()\">Test Error Handling</button>
    </div>

    <div class=\"card\">
        <h2>Output</h2>
        <div id=\"output\"></div>
    </div>

    <script>
        function log(message, type = 'info') {
            const output = document.getElementById('output');
            const timestamp = new Date().toLocaleTimeString();
            const className = type === 'success' ? 'success' : type === 'error' ? 'error' : 'info';
            output.innerHTML += `<div class=\"${className}\">[${timestamp}] ${message}</div>`;
            output.scrollTop = output.scrollHeight;
        }

        async function testPing() {
            log('Calling ping command...', 'info');
            try {
                const result = await window.__LAURI__.invoke('ping', {});
                log(`Success: ${JSON.stringify(result)}`, 'success');
            } catch (error) {
                log(`Error: ${error}`, 'error');
            }
        }

        async function testGreet() {
            log('Calling greet command...', 'info');
            try {
                const result = await window.__LAURI__.invoke('greet', { name: 'World' });
                log(`Success: ${result}`, 'success');
            } catch (error) {
                log(`Error: ${error}`, 'error');
            }
        }

        async function testEcho() {
            log('Calling echo command...', 'info');
            try {
                const message = 'Hello from JavaScript!';
                const result = await window.__LAURI__.invoke('echo', { message: message });
                log(`Success: ${result}`, 'success');
            } catch (error) {
                log(`Error: ${error}`, 'error');
            }
        }

        async function testError() {
            log('Calling unknown command (should fail)...', 'info');
            try {
                const result = await window.__LAURI__.invoke('unknownCommand', {});
                log(`Unexpected success: ${result}`, 'error');
            } catch (error) {
                log(`Expected error: ${error}`, 'success');
            }
        }

        // Log when bridge is ready
        if (window.__LAURI__) {
            log('Lauri bridge is ready!', 'success');
        } else {
            log('WARNING: Lauri bridge not found!', 'error');
        }
    </script>
</body>
</html>")

;;; Test handlers
(defun handler-ping (args)
  "Simple ping handler that returns pong"
  (declare (ignore args))
  (format t "[Test] Ping handler called~%")
  "pong")

(defun handler-greet (args)
  "Greet handler that takes a name"
  (let ((name (getf args :|name| "Anonymous")))
    (format t "[Test] Greet handler called with name: ~A~%" name)
    (format nil "Hello, ~A! This message came from Lisp!" name)))

(defun handler-echo (args)
  "Echo handler that returns the message"
  (let ((message (getf args :|message| "")))
    (format t "[Test] Echo handler called with message: ~A~%" message)
    (format nil "Echo: ~A" message)))

;;; Main function
(defun main ()
  "Run the Lauri test application"
  (format t "~%")
  (format t "========================================~%")
  (format t "  Lauri Framework Test Application~%")
  (format t "========================================~%")
  (format t "~%")

  ;; Save HTML to temp file
  (let ((html-path "/tmp/lauri-test.html"))
    (with-open-file (stream html-path
                            :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
      (write-string *test-html* stream))
    (format t "Test HTML saved to: ~A~%" html-path)

    ;; Register handlers
    (register-handler "ping" #'handler-ping)
    (register-handler "greet" #'handler-greet)
    (register-handler "echo" #'handler-echo)

    ;; Create app
    (create-app :name "Lauri Test"
                :window-title "Lauri Framework Test"
                :width 800
                :height 600
                :url (format nil "file://~A" html-path)
                :enable-dev-tools t)

    ;; Run app
    (run-app)))

;;; Entry point
(main)
