%% Read before the score, only in the editor. It links every note on the page to its place in
%% the source.
%%
%% LilyPond's fast SVG output has no links. So each note head gets a color of its own, too
%% close to black to see, and the log says which note has which color. Accidentals get the
%% color of their note, plus one in blue.

\version "2.26.0"

#(define editor-note-count 0)
#(define editor-note-colors (make-hash-table))

#(define (editor-log . items)
   (display (string-join (cons "@editor" (map (lambda (x) (format #f "~a" x)) items)) " "))
   (newline))

#(define (editor-event-color event extra)
   (let ((index (or (hashq-ref editor-note-colors event)
                    (begin
                     (set! editor-note-count (1+ editor-note-count))
                     (hashq-set! editor-note-colors event editor-note-count)
                     editor-note-count))))
     ;; Red and green hold five bits each, and blue holds two more, then the extra bit.
     (list (/ (logand index 31) 255.0)
           (/ (logand (ash index -5) 31) 255.0)
           (/ (+ 16 extra (* 2 (logand (ash index -10) 7))) 255.0))))

#(define (editor-note-head-color grob)
   (let* ((event (event-cause grob))
          (origin (and event (ly:event-property event 'origin)))
          (place (and (ly:input-location? origin) (ly:input-file-line-char-column origin))))
     (if place
         (let ((color (editor-event-color event 0)))
           (editor-log "note" (hashq-ref editor-note-colors event)
             (second place) (third place)
             (exact->inexact (ly:moment-main (grob::when grob)))
             (* (ly:output-def-lookup (ly:grob-layout grob) 'output-scale)
                (ly:staff-symbol-staff-space grob))
             (first place))
           color)
         black)))

#(define (editor-accidental-color grob)
   (let ((event (event-cause grob)))
     (if event (editor-event-color event 1) black)))

% The names of the notes that the key signature alters.
#(define (editor-key-color grob)
   (apply editor-log "key" (exact->inexact (ly:moment-main (grob::when grob)))
     (filter-map
      (lambda (entry)
        (let* ((step (if (pair? (car entry)) (cdar entry) (car entry)))
               (alteration (if (pair? (cdr entry)) (cadr entry) (cdr entry)))
               (name (find (lambda (n)
                             (and (= (ly:pitch-notename (cdr n)) step)
                                  (= (ly:pitch-alteration (cdr n)) alteration)))
                       pitchnames)))
          (and name (car name))))
      (ly:grob-property grob 'alteration-alist '())))
   black)

\layout {
  \context {
    \Score
    \override NoteHead.color = #editor-note-head-color
    \override Accidental.color = #editor-accidental-color
    \override KeySignature.color = #editor-key-color
  }
}
