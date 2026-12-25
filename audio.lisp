(in-package :minecraft-3d)

;;;; SDL audio output for the procedural synth (sound.lisp).
;;;; cl-sdl2's audio support is minimal, so this talks to SDL2 through
;;;; CFFI directly: open a mono 16-bit device and queue synthesized
;;;; samples.  If no device is available the game stays silent.

(cffi:defcstruct sdl-audio-spec
  (freq :int)
  (format :uint16)
  (channels :uint8)
  (silence :uint8)
  (samples :uint16)
  (padding :uint16)
  (size :uint32)
  (callback :pointer)
  (userdata :pointer))

(cffi:defcfun ("SDL_OpenAudioDevice" %sdl-open-audio-device) :uint32
  (device :pointer)
  (iscapture :int)
  (desired (:pointer (:struct sdl-audio-spec)))
  (obtained (:pointer (:struct sdl-audio-spec)))
  (allowed-changes :int))

(cffi:defcfun ("SDL_QueueAudio" %sdl-queue-audio) :int
  (device :uint32)
  (data :pointer)
  (len :uint32))

(cffi:defcfun ("SDL_PauseAudioDevice" %sdl-pause-audio-device) :void
  (device :uint32)
  (pause-on :int))

(cffi:defcfun ("SDL_CloseAudioDevice" %sdl-close-audio-device) :void
  (device :uint32))

(cffi:defcfun ("SDL_GetQueuedAudioSize" %sdl-queued-audio-size) :uint32
  (device :uint32))

(defparameter *audio-device* 0)
(defparameter *sound-enabled* t)
(defparameter *sound-cache* (make-hash-table :test 'equal))

(defun init-audio ()
  (setf *sound-cache* (make-hash-table :test 'equal))
  (handler-case
      (cffi:with-foreign-objects ((desired '(:struct sdl-audio-spec))
                                  (obtained '(:struct sdl-audio-spec)))
        (cffi:foreign-funcall "memset" :pointer desired :int 0
                              :size (cffi:foreign-type-size
                                     '(:struct sdl-audio-spec))
                              :pointer)
        (setf (cffi:foreign-slot-value desired '(:struct sdl-audio-spec)
                                       'freq)
              +sample-rate+
              ;; AUDIO_S16SYS on little-endian machines.
              (cffi:foreign-slot-value desired '(:struct sdl-audio-spec)
                                       'format)
              #x8010
              (cffi:foreign-slot-value desired '(:struct sdl-audio-spec)
                                       'channels)
              1
              (cffi:foreign-slot-value desired '(:struct sdl-audio-spec)
                                       'samples)
              1024)
        (setf *audio-device*
              (%sdl-open-audio-device (cffi:null-pointer) 0
                                      desired obtained 0))
        (when (plusp *audio-device*)
          (%sdl-pause-audio-device *audio-device* 0)))
    (error (e)
      (format t "~&Audio unavailable (~A); continuing silent.~%" e)
      (setf *audio-device* 0)))
  *audio-device*)

(defun shutdown-audio ()
  (when (plusp *audio-device*)
    (%sdl-close-audio-device *audio-device*)
    (setf *audio-device* 0)))

(defun play-sound (kind &key (variant 0) (pitch 1.0d0))
  "Synthesize (cached) and queue a sound.  No-op when muted or when
too much audio is already queued."
  (when (and *sound-enabled* (plusp *audio-device*))
    ;; Cap the queue at ~1.5 seconds so effects never pile up.
    (when (< (%sdl-queued-audio-size *audio-device*)
             (* +sample-rate+ 2 3/2))
      (let* ((key (list kind variant (round (* pitch 20))))
             (samples (or (gethash key *sound-cache*)
                          (setf (gethash key *sound-cache*)
                                (synthesize kind :variant variant
                                                 :pitch pitch))))
             (count (length samples)))
        (cffi:with-foreign-object (buffer :int16 count)
          (dotimes (i count)
            (setf (cffi:mem-aref buffer :int16 i) (aref samples i)))
          (%sdl-queue-audio *audio-device* buffer (* count 2))))))
  nil)
