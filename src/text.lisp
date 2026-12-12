(in-package #:cl-hashline)

;;;; -- Logical Line Encoding --

(defun line-anchor (line)
  "Return the first four uppercase hexadecimal SHA-256 digits of UTF-8 LINE."
  (let ((digest (ironclad:digest-sequence
                 ':sha256 (babel:string-to-octets line :encoding ':utf-8))))
    (format nil "~2,'0X~2,'0X" (aref digest 0) (aref digest 1))))

(defun line-ending (content)
  "Return CRLF if CONTENT contains CRLF, otherwise LF."
  (if (search (format nil "~C~C" #\Return #\Newline) content)
      (format nil "~C~C" #\Return #\Newline)
      (string #\Newline)))

(defun mixed-line-endings-p (content)
  "Return true when CONTENT contains both LF and CRLF line endings."
  (let ((crlf-p nil)
        (lf-p   nil))
    (loop for position = (position #\Newline content)
            then (position #\Newline content :start (1+ position))
          while position
          do (if (and (plusp position)
                      (char= (char content (1- position)) #\Return))
                 (setf crlf-p t)
                 (setf lf-p t)))
    (and crlf-p lf-p)))

(defun final-newline-p (content)
  "Return true when CONTENT ends in LF, including CRLF."
  (and (plusp (length content))
       (char= (char content (1- (length content))) #\Newline)))

(defun join-lines (lines line-ending final-newline-p)
  "Join logical LINES, terminating the last line when requested or when empty."
  (with-output-to-string (stream)
    (loop with lf-p = (and (= 1 (length line-ending)) (char= #\Newline (char line-ending 0)))
          for (line . more) on lines
          do (write-string line stream)
             (when (or more final-newline-p (zerop (length line)))
               (when (and lf-p (plusp (length line))
                          (char= #\Return (char line (1- (length line)))))
                 (error 'invalid-operation :operation nil :reason ':ambiguous-cr-before-lf
                                           :field nil :value nil))
               (write-string line-ending stream)))))
