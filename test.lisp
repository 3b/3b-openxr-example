#++ (ql:quickload '(3b-openxr-example))
(in-package #:3b-openxr-test)


(defparameter *run* nil)

(defvar *window* nil)
(defvar *system* nil)
(defvar *session* nil)
(defvar *stage-space* nil)
(defvar *aim-space* nil)
(defvar *hand* nil)

(defparameter *xr-state* :unknown)

(defmethod glop:on-resize (window w h)
  (declare (ignore window))
  (gl:viewport 0 0 w h)
  (format t "Resize: ~Sx~S~%" w h))

(defmethod glop:on-draw (window)
  (declare (ignore window))
  (format t "Draw~%"))

(defmethod glop:on-mouse-motion (window x y dx dy)
  (declare (ignore window x y dx dy))
  #++(format t "Mouse motion~%"))

(defmethod glop:on-close (window)
  (declare (ignore window))
  (format t "Close~%"))

(defmethod glop:on-key (window pressed keycode keysym text)
  (format t "Key ~:[released~;pressed~]: ~D (~S ~S)~%" pressed keycode keysym text)
  (format t "Key pressed: ~S~%" (glop:key-pressed keycode))
  (when (and (not pressed) (eq keysym :escape))
    (glop:push-close-event window))
  (case keysym
    (:h (glop:hide-cursor window))
    (:j (glop:show-cursor window))
    (:left (decf (glop:window-x window)))
    (:right (incf (glop:window-x window)))
    (:up (decf (glop:window-y window)))
    (:down (incf (glop:window-y window)))
    (:page-up (progn (incf (glop:window-width window) 10)
                     (incf (glop:window-height window) 10)))
    (:page-down (progn (decf (glop:window-width window) 10)
                       (decf (glop:window-height window) 10)))))

(defmethod glop:on-button (window pressed button)
  (declare (ignore window))
  (format t "Button ~:[released~;pressed~]: ~S~%" pressed button))

(defun make-swapchains (session views format1)
  (loop
    for v in views
    collect
    (xr:create-swapchain/gl session format1
                            (getf v ':recommended-image-rect-width)
                            (getf v ':recommended-image-rect-height)
                            :usage-flags
                            '(:color-attachment :sampled)
                            :sample-count
                            (getf v ':recommended-swapchain-sample-count))))

(defmacro with-swapchains* ((var init) &body body)
  `(let ((,var ,init))
     (format t "created swapchains: ~s~%" ,var)
     (unwind-protect
          (progn ,@body)
       (format t "destroy swapchains: ~s~%" ,var)
       (map 'nil #'xr:destroy-swapchain ,var))))

(defun select-format (preferred available)
  (loop for i in (loop for i in preferred
                       collect (cffi:foreign-enum-value '%gl:enum i))
        when (member i available)
          return i))

(defclass action-set ()
  ((action-sets :reader action-sets :initarg :action-sets)
   (actions :initform (make-hash-table) :reader actions)))

(defun get-action (action action-set)
  (gethash action (actions action-set)))

(defun (setf get-action) (new action action-set)
  (setf (gethash action (actions action-set)) new))

(defun configure-actions (session)
  ;; https://registry.khronos.org/OpenXR/specs/1.0/html/xrspec.html#_action_overview
  ;; create an action set
  (let* ((in-game (xr:create-action-set  "gameplay"
                                         :localized-name "Gameplay"
                                         :priority 0))
         (aim (xr:create-action in-game "aim" :pose-input))
         (teleport (xr:create-action in-game "teleport" :boolean-input))
         (haptics (xr:create-action in-game "player-hit" :vibration-output
                                    :localized-name "Player Hit"))
         (trigger-click-path (xr:string-to-path "/user/hand/right/input/trigger/click"))
         (haptic-path (xr:string-to-path "/user/hand/right/output/haptic"))
         (aim-path (xr:string-to-path "/user/hand/left/input/aim"))
         (interaction-profile (xr:string-to-path "/interaction_profiles/valve/index_controller"))
         (action-sets (make-instance 'action-set
                                     :action-sets (vector in-game))))
    (setf (get-action :teleport action-sets) teleport)
    (setf (get-action :haptics action-sets) haptics)
    (setf (get-action :aim action-sets) aim)
    (setf *aim-space* (xr:create-action-space session aim))
    (xr:suggest-interaction-profile-bindings interaction-profile
                                             teleport trigger-click-path
                                             haptics haptic-path
                                             aim aim-path)
    (xr:attach-session-action-sets session (action-sets action-sets))
    action-sets))

(defparameter *foo* t)

(defun update-actions (session action-sets)
  (xr:with-debug-utils-label (session "update-actions")
    (when (or (eql *xr-state* :focused))
      (xr:sync-actions session (action-sets action-sets))
      (let ((tp (xr:get-action-state-boolean session
                                             (get-action :teleport action-sets))))
        (when *foo*
          (xr:apply-haptic-feedback session (get-action :haptics action-sets)
                                    :frequency 3000.0 :amplitude 1.0
                                    :duration (xr:seconds-to-time 0.3))
          (setf *foo* nil))
        (when (getf tp :changed)
          (format t " teleport state -> ~s~%" tp)
          (format t "instance = ~s: ~s~%" xw::*instance* (xr:get-instance-properties))
          (when *system*
            (format t "system ~s = ~s~%" *system*
                    (xr:get-system-properties *system*))
            (format t "view configurations: ~s~%"
                    (xr:enumerate-view-configurations *system*))
            (loop for i in (xr:enumerate-view-configurations *system*)
                  do (format t "  ~s~%" (xr:get-view-configuration-properties
                                         *system* i)))
            (let ((ip (xr:get-current-interaction-profile
                       session (xr:string-to-path
                                "/user/hand/right"))))
              (format t "right hand interaction profile = ~s~% = ~s~%"
                      ip (xr:path-to-string ip)))
            (let ((s (xr:enumerate-bound-sources-for-action
                      session (get-action :teleport action-sets))))
              (format t "sources for teleport: ~s~% = ~s~%"
                      s
                      (mapcar 'xr:path-to-string s))
              (format t " = ~s~%"
                      (mapcar (a:curry #'xr:get-input-source-localized-name session)
                              s)))
            (format t "refresh rates = ~s~% currently ~s~%"
                    (xr:enumerate-display-refresh-rates-fb session)
                    (xr:get-display-refresh-rate-fb session)))
          (xr:submit-debug-utils-message-ext "debug message test"
                                             :message-id "debug-test"
                                             :function-name "update-actions"
                                             :severity :info-ext)
          (xr:session-insert-debug-utils-label-ext session (cffi:null-pointer))
          (when (getf tp :current)
            (xr:apply-haptic-feedback session (get-action :haptics action-sets)
                                      :frequency 200.0 :amplitude 0.5
                                      :duration (xr:seconds-to-time 0.05))))))))

(defun dispatch-xr-events (session)
  ;;https://registry.khronos.org/OpenXR/specs/1.0/html/xrspec.html#events
  (xr:poll-event-case ()
    (:session-state-changed
     (format t "session state changed ~x -> ~s @ ~s~%"
             xr:session xr:state xr:time)
     (setf *xr-state* %:state)
     (case %:state
       (:idle
        ;; The initial state after calling xrCreateSession or
        ;; returned to after calling xrEndSession.
        )
       (:ready
        ;; The application is ready to call xrBeginSession and
        ;; sync its frame loop with the runtime.
        (xr:begin-session session :primary-stereo))
       (:synchronized
        ;; The application has synced its frame loop with the
        ;; runtime but is not visible to the user.
        )
       (:visible
        ;; The application has synced its frame loop with the
        ;; runtime and is visible to the user but cannot receive
        ;; XR input.
        )
       (:focused
        ;; The application has synced its frame loop with the
        ;; runtime, is visible to the user and can receive XR
        ;; input.
        )
       (:stopping
        ;; The application should exit its frame loop and call
        ;; xrEndSession.
        (xr:end-session session)
        (glop:push-close-event *window*))
       (:loss-pending
        ;; The session is in the process of being lost. The
        ;; application should destroy the current session and
        ;; can optionally recreate it.
        (glop:push-close-event *window*))
       (:exiting
        ;; The application should end its XR experience and not
        ;; automatically restart it.
        (glop:push-close-event *window*))))
    #++(:instance-loss-pending
        (format t "session instance loss pending @ ~s~%"
                %:loss-time))
    #++(:events-lost
        (format t "!!events lost! ~s~%" %:lost-event-count))
    #++(:interaction-profile-changed
        (format t "interaction profile changed for session ~x~%"
                %:session))
    #++(:type-event-data-reference-space-change-pending
        (format t "session #x~x reference space change pending @ ~s~%"
                %:session %:change-time)
        (format t "  type -> ~s, pose-valid ~s~%"
                %:reference-space-type %:pose-valid)
        (format t "  pose in prev space: ~s~%" %:pose-in-previous-space))
    #++(:type-event-data-perf-settings-ext
        (format t "event data perf settings: domain ~s subdomain ~s, from ~s to ~s~%" %:domain %:sub-domain %:from-level %:to-level))
    #++(:type-event-data-visibility-mask-changed-khr
        (format t "event data visibility mask changed for session ~x: configuration ~s mutable ~s~%"
                %:session %:view-configuration-type
                %:view-index))))

(defvar *tex* nil)

(defun draw-window-frame (win)
  (case *xr-state*
    (:unknown (gl:clear-color 1 0.5 1 1))
    (:idle (gl:clear-color 0.5 0.5 1 1))
    (:ready (gl:clear-color 0.24 0.5 0.5 1))
    (:synchronized (gl:clear-color 0.1 0.7 0.4 1))
    (:visible (gl:clear-color 0.1 0.7 0.3 1))
    (:focused (gl:clear-color 0 1 0 1))
    (:stopping (gl:clear-color 1 1 0.5 1))
    (:loss-pending (gl:clear-color 1 0.5 0.25 1))
    (:exiting (gl:clear-color 1 0 0 1))
    (t (gl:clear-color 1 0 1 1)))
  #++ #++ #++(gl:viewport 0 0 800 600)
  (gl:clear :color-buffer)
  (gl:with-pushed-matrix* (:modelview)
    (gl:load-identity)
    (gl:scale (/ 800) (/ 600) 1)
    (gl:with-primitive :quads
      (flet ((q (x y w h &optional (z 0))
               (gl:tex-coord 0 0)
               (gl:vertex (- x w) (- y h) z)
               (gl:tex-coord 0 1)
               (gl:vertex (- x w) (+ y h) z)
               (gl:tex-coord 1 1)
               (gl:vertex (+ x w) (+ y h) z)
               (gl:tex-coord 1 0)
               (gl:vertex (+ x w) (- y h) z)))
        #++(loop for i from 1 to 2
                 for x = (* 200 (mod (1- i) 3))
                 for y = (* 200 (floor (1- i) 3))
                 do (gl:bind-texture :texture-2d i)
                    (gl:color 1 1 1 1)
                    (q x y 90 90))
        #++(gl:bind-texture :texture-2d 0))))
  (glop:swap-buffers win))

(defvar *fbo* nil)

(defun make-fbo (w h)
  (let ((fb (gl:create-framebuffer))
        (db (gl:create-renderbuffer)))
    (format t "creating fbo ~sx~s~%" w h)
    (%gl:named-renderbuffer-storage db :depth-component24 w h)
    (%gl:named-framebuffer-renderbuffer fb :depth-attachment :Renderbuffer db)
    (setf *fbo* (list fb db))))

(defun pose-matrix (position orientation)
  (cond
    ((and position orientation)
     (sb-cga:matrix* (sb-cga:translate position) (quat-matrix orientation)))
    (position (sb-cga:translate position))
    (t (sb-cga:identity-matrix))))

(defun draw-hand (hand at)
  (xr:with-debug-utils-label (*session* "hand")
    (let ((loc (xr:locate-hand-joints-ext hand *stage-space* at)))
      (when loc
        (flet ((tet (r)
                 (let* ((+x (* r (cos #.(float (* pi 30/180) 1.0))))
                        (-x (- +x))
                        (y (- (* r (sin #.(float (* pi 30/180) 1.0)))))
                        (z (* r -2)))
                   (gl:vertex  0 r 0)
                   (gl:vertex -x y 0)
                   (gl:vertex +x y 0)

                   (gl:vertex -x y 0)
                   (gl:vertex  0 0 z)
                   (gl:vertex +x y 0)

                   (gl:vertex  0 r 0)
                   (gl:vertex  0 0 z)
                   (gl:vertex -x y 0)

                   (gl:vertex  0 r 0)
                   (gl:vertex +x y 0)
                   (gl:vertex  0 0 z))))
          (gl:disable :texture-2d)
          (loop for (nil p nil r) across loc
                when p
                  do (gl:with-pushed-matrix* (:modelview)
                       (gl:mult-matrix (pose-matrix (xr:pose-position p)
                                                    (xr:pose-orientation p)))
                       (gl:color 0.08 0.0 1 1)
                       (gl:with-primitive :triangles
                         (tet r)))))))))

(defvar *hh* nil)

(defun draw-xr-frame/1 (view at)
  at
  (when *fbo*
    (let ((vx (xr:projection-view-image-left view))
          (vy (xr:projection-view-image-top view))
          (vw (xr:projection-view-image-right view))
          (vh (xr:projection-view-image-bottom view))
          (image (xr:projection-view-image view)))
      ;;(format t "~s~%" *fbo*)
      (gl:named-framebuffer-texture (car *fbo*) :color-attachment0 image 0)
      (gl:bind-framebuffer :framebuffer (car *fbo*))
      #++(format t "status = ~s~%" (gl:check-named-framebuffer-status
                                    (car *fbo*) :framebuffer))
      #++
      (xw::once
       (format t "~s ~s ~s ~s ~s~%" image vx vy vw vh))
      (gl:viewport vx vy vw vh)
      (gl:clear-color 0.1 0.4 0.9 1)
      (gl:clear :color-buffer :depth-buffer)
      (gl:enable :depth-test)
      (flet ((q (x y w h &optional (z 0))
               (gl:tex-coord 0 0)
               (gl:vertex (- x w) (- y h) z)
               (gl:tex-coord 0 1)
               (gl:vertex (- x w) (+ y h) z)
               (gl:tex-coord 1 1)
               (gl:vertex (+ x w) (+ y h) z)
               (gl:tex-coord 1 0)
               (gl:vertex (+ x w) (- y h) z))
             (fq (x z w h &optional (y 0))
               (gl:tex-coord 0 0)
               (gl:vertex (- x w) y (- z h))
               (gl:tex-coord 0 1)
               (gl:vertex (- x w) y (+ z h))
               (gl:tex-coord 1 1)
               (gl:vertex (+ x w) y (+ z h))
               (gl:tex-coord 1 0)
               (gl:vertex (+ x w) y (- z h))))
        (let* ((*random-state* (make-random-state))
               (fov (xr:projection-view-fov view))
               (n (frustum (xr:angle-left fov) (xr:angle-right fov)
                           (xr:angle-up fov) (xr:angle-down fov)
                           0.1 250.0))
               (p (xr:projection-view-position view))
               (o (xr:projection-view-orientation view)))

          (gl:with-pushed-matrix* (:projection)
            (gl:load-identity)
            (gl:mult-matrix n)
            (gl:with-pushed-matrix* (:modelview)
              (gl:load-identity)
              (gl:mult-matrix (sb-cga:inverse-matrix
                               (pose-matrix p o)))
              (gl:with-primitive :quads
                #++(loop for i from 1 to 100
                         for x = (* 2 (mod (1- i) 3))
                         for y = (* 2 (floor (1- i) 3))
                         do (gl:color (+ 0.5 (random 1.0))
                                      (+ 0.5 (Random 1.0))
                                      (+ 0.5 (random 1.0)) 1)
                            (q x y 0.9 0.9 (- (random 20.0) 10)))
                (loop repeat 250
                      for w = (+ 0.01 (random 1.0))
                      do (gl:color (+ 0.1 (random 1.0))
                                   (+ 0.1 (Random 1.0))
                                   (+ 0.1 (random 1.0)) 1)
                         (q (- (random 20.0) 10)
                            (- (random 20.0) 10)
                            w w
                            (- (random 20.0) 10))
                         (fq (- (random 20.0) 10)
                             (- (random 20.0) 10)
                             w w
                             (- (random 20.0) 10))))
              (setf *hh*
                    (list *aim-space* *stage-space* *hand*))
              (when (and *aim-space* *stage-space*)
                (let* ((pose (xr:locate-space *aim-space* *stage-space* at))
                       (m (pose-matrix (xr:pose-position pose)
                                       (xr:pose-orientation pose))))
                  (gl:with-pushed-matrix* (:modelview)
                    (gl:mult-matrix m)
                    (gl:with-primitive :triangles
                      (gl:color 1 0 0 1)
                      (gl:vertex 0 0 -0.1)
                      (gl:color 1 1 1 1)
                      (gl:vertex -0.01 0 0)
                      (gl:vertex 0.01 0 0)
                      (let ((v (xr:pose+velocity-velocity pose)))
                        (when v
                          (gl:color 0 0 1 1)
                          (gl:vertex (xr:x v) (xr:y v) (xr:z v))
                          (gl:vertex -0.01 0 0)
                          (gl:vertex 0.01 0 0)))
                      (let ((v (xr:pose+velocity-angular-velocity pose)))
                        (when v
                          (gl:color 0 1 0 1)
                          (gl:vertex (* 0.001 (xr:x v))
                                     (* 0.001 (xr:y v))
                                     (* 0.001 (xr:z v)))
                          (gl:vertex -0.01 0 0)
                          (gl:vertex 0.01 0 0)))))))
              (when (and *session* (eql *xr-state* :focused))
                (let* ((b (xr:get-reference-space-bounds-rect *session*
                                                              :stage)))
                  (when (vectorp b)
                    (let ((w (/ (xr:width b) 2))
                          (h (/ (xr:height b) 2))
                          (sw 0.01))
                      (gl:disable :depth-test)
                      (gl:enable :blend)
                      (gl:blend-func :src-alpha :one-minus-src-alpha)
                      (gl:with-primitive :quads
                        (gl:color 1 1 1 0.3)
                        (fq 0 0 w h))
                      (gl:enable :depth-test)
                      (gl:with-primitive :quads
                        (gl:color 0 0 1 1)
                        (loop for i from -5 to 5
                              do (fq (* w (/ i 5)) (/ sw -2)
                                     sw (+ h sw)
                                     0.01)
                                 (fq (/ sw -2) (* h (/ i 5))
                                     (+ w sw) sw
                                     0.01)))))))
              (when (and *stage-space* *hand* (eql *xr-state* :focused))
                (gl:enable :depth-test)
                (draw-hand *hand* at))))))
      #++(gl:named-framebuffer-texture (car *fbo*) :color-attachment0 0 0)
      (gl:bind-framebuffer :framebuffer 0))))

(defvar *views* nil)

(defun draw-xr-frame (session swapchains view-config space)
  (multiple-value-bind (render at period)
      (xr:wait-frame session)
    (declare (ignorable period))
    #++(xw::once (format t "waited: at ~s~%" at))
    ;; vr rendering
    (xr:with-debug-utils-label (session "frame")
      (xr:with-frame (session space at layers)
        (when render
          (loop with views = (xr:locate-views session at view-config space)
                for view in views
                for swapchain in swapchains
                for images = (xr:swapchain-images swapchain)
                for w = (xr:swapchain-width swapchain)
                for h = (xr:swapchain-height swapchain)
                do (setf *views* views)
                   (xr:with-swapchain-image/1 (index swapchain)
                     (setf (xr:projection-view-image view) (aref images index)
                           (xr:projection-view-image-right view) w
                           (xr:projection-view-image-bottom view) h
                           (xr:projection-view-index view) index
                           (xr:projection-view-swapchain view) swapchain)
                     (draw-xr-frame/1 view at)
                     (vector-push-extend view layers))
                   (xr:session-insert-debug-utils-label-ext session "frame2")))))))

(defun run ()
  (format t "~&~%layers:~s~%"
          (sort (xr:enumerate-api-layer-properties)
                'string< :key (a:rcurry #'getf :name)))
  (format t "extensions:~s~%"
          (sort (xr:enumerate-instance-extension-properties nil)
                'string< :key (a:rcurry #'getf :name)))
  (when (position "XR_APILAYER_LUNARG_core_validation"
                  (xr:enumerate-api-layer-properties)
                  :test 'string=
                  :key (a:rcurry 'getf :name))
    (format t "extensions/validation:~s~%"
            (sort (xr:enumerate-instance-extension-properties
                   "XR_APILAYER_LUNARG_core_validation")
                  'string< :key (a:rcurry #'getf :name))))

  (float-features:with-float-traps-masked (:invalid)
    (xr:with-instance (:extensions
                       (list %:ext-debug-utils-extension-name
                                        ;%:ext-dpad-binding-extension-name
                             %:ext-hand-joints-motion-range-extension-name
                             %:ext-hand-tracking-extension-name
                             %:ext-palm-pose-extension-name
                             %:fb-display-refresh-rate-extension-name
                             %:khr-opengl-enable-extension-name
                             %:khr-composition-layer-depth-extension-name
                             %:khr-visibility-mask-extension-name
                                        ;#+windows
                             %:khr-win32-convert-performance-counter-time-extension-name)
                       :layers
                       (when (xr:layer-available-p
                              "XR_APILAYER_LUNARG_core_validation")
                         (list "XR_APILAYER_LUNARG_core_validation"))
                       :application-name "testing"
                       :message-severities '(:error-ext :warning-ext
                                             :verbose-ext :info-ext)
                       :message-types '(:general-ext :validation-ext
                                        :performance-ext :conformance-ext)
                       :user-callback (cffi:get-callback 'xw::debug-messenger-callback))
      (format t "instance = ~s: ~s~%" xw::*instance* (xr:get-instance-properties))
      (xr:with-debug-messsenger (messsenger
                                 :message-severities '(:error-ext :warning-ext
                                                       :verbose-ext :info-ext)
                                 :message-types '(:general-ext :validation-ext
                                                  :performance-ext :conformance-ext)
                                 :user-callback (cffi:get-callback 'xw::debug-messenger-callback)
                                 :user-data 1)
        (setf *system* nil)
        (let* ((system-id (xr:get-system :head-mounted-display))
               (*system* system-id))
          (format t ":head-mounted-display system = #x~x~%" system-id)
          (format t "system  = ~s~%" (xr:get-system-hand-tracking-properties-ext
                                      system-id))
          (let ((blend-modes (xr:enumerate-environment-blend-modes
                              system-id :primary-stereo)))
            (format t ":primary-stereo blend modes:~%~{  ~s~%~}"
                    blend-modes)
            (let ((gl-req (xr:get-opengl-graphics-requirements-khr system-id))
                  (*fbo* nil))
              (format t "GL version requirements: ~s~%" gl-req)
              (glop:with-window (win "OpenXR test" 800 600
                                     :x -1000 :y 32
                                        ; :major (first (getf gl-req :min-api))
                                        ; :minor (second (getf gl-req :min-api))
                                     )
                (setf *window* win)
                (glop::swap-interval *window* 0)
                (format t "GL Context version: ~a~%" (gl:get-string :version))
                (glop:show-window win)
                (gl:clear-color 0.3 0.3 1.0 0)
                (setf *run* t)
                (format t "hdc = ~s,~%hglrc=~s?~%"
                        (glop::win32-window-dc win)
                        (glop::wgl-context-ctx (glop::window-gl-context win)))
                (xr:with-session (session system-id :gl-win32
                                          :hdc (glop::win32-window-dc win)
                                          :hglrc (glop::wgl-context-ctx (glop::window-gl-context win)))
                  (xr:with-debug-utils-label (session "session")
                    (let* ((*session* session)
                           (spaces (xr:enumerate-reference-spaces session))
                           (space (or (loop for i in '(:stage :local-floor-ext
                                                       :local :view)
                                            when (member i spaces)
                                              return i)
                                      (car spaces))))
                      (format t "spaces = ~s~%" spaces)
                      (format t "  using ~s~%" space)
                      (xr:with-reference-space (space session space)
                        (let* ((views (xr:enumerate-view-configuration-views
                                       system-id :primary-stereo))
                               (formats (xr:enumerate-swapchain-formats session))
                               (format (select-format
                                        '(:rgba16 :rgba16f :rgb16f)
                                        formats))
                               (*stage-space* space)
                               (*hand* (xr:create-hand-tracker-ext
                                        session :right-ext)))
                          (format t ":primary stereo views ~s~%" views)
                          (format t "swapchain formats = ~s~%" formats)
                          (format t " = ~s~%"
                                  (loop for i in formats
                                        collect (cffi:foreign-enum-keyword
                                                 '%gl:enum i)))
                          (format t " using ~s (~s)~%" format
                                  (cffi:foreign-enum-keyword '%gl:enum format))
                          (xr:set-debug-utils-object-name-ext
                           *hand* "{right hand tracker}")
                          (with-swapchains* (swapchains
                                             (make-swapchains session views format))
                            (make-fbo (loop for i in swapchains
                                            maximize (xr:swapchain-width i))
                                      (loop for i in swapchains
                                            maximize (xr:swapchain-height i)))
                            (let ((actions (configure-actions session)))
                              (format t "running main loop...~%")
                              (xr:with-debug-utils-label (session "main-loop")
                                (loop with start = (get-internal-real-time)
                                      with frames = 0
                                      for now = (get-internal-real-time)
                                      while (glop:dispatch-events win :blocking nil)
                                      do ;; update vr stuff
                                         (update-actions session actions)
                                         (dispatch-xr-events session)
                                         (with-simple-restart (continue "continue")
                                           (draw-window-frame win))
                                         (when (member *xr-state* '(:ready
                                                                    :synchronized
                                                                    :visible
                                                                    :focused))
                                           (draw-xr-frame session swapchains
                                                          :primary-stereo space))
                                         (incf frames)
                                         (when (> (- now start)
                                                  (* 10 internal-time-units-per-second))
                                           (let ((d (- now start)))
                                             (format t "~s frames in ~s sec = ~s fps (~s ms)~%"
                                                     frames
                                                     (float (/ d internal-time-units-per-second))
                                                     (float (/ frames
                                                               (/ d internal-time-units-per-second)))
                                                     (float (/ (/ d internal-time-units-per-second)
                                                               frames)))
                                             (setf start now
                                                   frames 0)))
                                      unless *run*
                                        do (glop:close-window win)
                                           (loop-finish)))
                              (when *fbo*
                                (gl:bind-framebuffer :draw-framebuffer 0)
                                (gl:delete-renderbuffer (second *fbo*))
                                (gl:delete-framebuffer (first *fbo*))
                                (setf *fbo* nil))
                              (xr:end-session session))))))))
                (glop:dispatch-events win :blocking nil)))))))))

(defun dump-info ()
  (xr:with-instance (:extensions
                     (list %:ext-debug-utils-extension-name
                                        ;%:ext-dpad-binding-extension-name
                           %:ext-hand-joints-motion-range-extension-name
                           %:ext-hand-tracking-extension-name
                           %:ext-palm-pose-extension-name
                           %:fb-display-refresh-rate-extension-name
                           %:khr-opengl-enable-extension-name
                           %:khr-composition-layer-depth-extension-name
                           %:khr-visibility-mask-extension-name
                                        ;#+windows
                           %:khr-win32-convert-performance-counter-time-extension-name
                           )
                     :layers
                     (when (xr:layer-available-p
                            "XR_APILAYER_LUNARG_core_validation")
                       (list "XR_APILAYER_LUNARG_core_validation"))
                     :application-name "testing"
                     :message-severities '(:error-ext :warning-ext
                                           :verbose-ext :info-ext)
                     :message-types '(:general-ext :validation-ext
                                      :performance-ext :conformance-ext)
                     :user-callback (cffi:get-callback 'xw::debug-messenger-callback))
    (let ((system (xr:get-system :head-mounted-display)))
      (format t "system = ~s~%" system)
      (xr:get-opengl-graphics-requirements-khr system)
      (glop:with-window (win "OpenXR test" 800 600
                             :x -1000 :y 32
                                        ; :major (first (getf gl-req :min-api))
                                        ; :minor (second (getf gl-req :min-api))
                             )
        (setf *window* win)
        (glop::swap-interval *window* 0)
        (format t "GL Context version: ~a~%" (gl:get-string :version))
        (glop:show-window win)
        (gl:clear-color 0.3 0.3 1.0 0)
        (let ((hdc (glop::win32-window-dc win))
              (hglrc (glop::wgl-context-ctx (glop::window-gl-context win))))
          ;; assume we got an HDC and HGLRC somewhere, and system was created as
          ;; above.
          (xr:with-session (session system :gl-win32 :hdc hdc :hglrc hglrc)
            (xr:with-debug-utils-label (session "session")
              (format t " reference spaces: ~s~%"
                      (xr:enumerate-reference-spaces session))
              (format t " views: ~s~%"
                      (xr:enumerate-view-configuration-views system :primary-stereo))
              (format t "swapchain formats: ~s~%"
                      (xr:enumerate-swapchain-formats session))
              ;; that returns gl enums since we created a gl session, convert
              ;; them to keywords
              (format t "swapchain formats: ~s~%"
                      (loop for i in (xr:enumerate-swapchain-formats session)
                            collect (cffi:foreign-enum-keyword '%gl:enum i))))))))))


#++
(ql:quickload '(3b-openxr-example))
#++
(dump-info)
#++
(run)
