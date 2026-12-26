%% What the usuls in usul-notation.ily are built from: beams, barlines and the kudüm staff.
%%
%% By Adam Good, 2012.

\version "2.26.0"

%%%%%%%%%% Beams

% An usul's beams follow Timing.beatStructure, in beats of its time signature. This makes
% an exception for one note value and everything shorter: \beamGroups 1/16 4,4,4,4,2 beams
% sixteenths in four groups of four and one of two.
beamGroups =
#(define-music-function (note groups) (fraction? number-list?)
   #{ \set Timing.beamExceptions = #`((end . ((,note . ,groups)))) #})

% Beams that never go past a quarter note, whatever the time signature counts in. There are
% enough beats for the longest usul, Zencîr. Goes after \time.
quarterBeams = {
  \set Timing.beatBase = #1/4
  \set Timing.beatStructure = #(make-list 120 1)
  \set Timing.beamExceptions = #'()
}

%%%%%%%%%% Barlines

% Puts a barline anywhere and starts counting beats again after it. Only a real barline
% makes a new bar number: dotted ("!") and invisible ("") ones are inside an usul.
nibar =
#(define-music-function (type) (string?)
   (define new-bar? (not (member type '("!" ""))))
   (define (start-counting-again context)
     (define (set name value)
       (ly:context-set-property!
        (ly:context-property-where-defined context name) name value))
     (define (add-one name)
       (set name (1+ (ly:context-property context name))))
     (let ((position (ly:context-property context 'measurePosition)))
       (if (< 0 (ly:moment-main-numerator position))
           (begin
            (add-one 'internalBarNumber)
            (if new-bar?
                (begin
                 (add-one 'currentBarNumber)
                 ;; Otherwise a number here is in brackets, as if inside a bar.
                 (ly:context-set-property!
                  (ly:context-property-where-defined context 'currentBarNumber)
                  'measureStartNow #t)))
            (set 'measurePosition
                 (ly:make-moment 0 1
                   (ly:moment-grace-numerator position)
                   (ly:moment-grace-denominator position)))))))
   #{ \bar $type \applyContext #start-counting-again #})

% The barlines of one cycle: \usulBars 4 6,4,4 is a dotted barline after 6 and after 4
% more quarter notes, and a full one at the end.
usulBars =
#(define-music-function (unit groups) (index? number-list?)
   (define (group beats type)
     #{ \skip $(ly:make-duration (ly:intlog2 unit) 0 beats) \nibar $type #})
   (make-sequential-music
    (append (map (lambda (beats) (group beats "!")) (drop-right groups 1))
            (list (group (last groups) "|")))))

% A dotted barline that doesn't start a new count, unlike \nibar, so that bar checks at the end
% of the cycle still work. An accidental lasts only as far as the next one.
dottedLine = {
  \bar "!"
  \context Staff \applyContext
  #(lambda (context)
     (ly:context-set-property! context 'localAlterations
                               (ly:context-property context 'keyAlterations)))
}

% The dotted barlines of one cycle, with the same numbers as \usulBars. The full barline at
% the end comes from the time signature.
dottedBars =
#(define-music-function (unit groups) (index? number-list?)
   (define (skip beats) #{ \skip $(ly:make-duration (ly:intlog2 unit) 0 beats) #})
   (make-sequential-music
    (append (append-map (lambda (beats) (list (skip beats) dottedLine)) (drop-right groups 1))
            (list (skip (last groups))))))

%%%%%%%%%% Kudüm

% The two drums, as note names: kdl is the low one, for düm, and kdh the high one, for tek.
drumPitchNames = #'((kdl . loconga) (kdh . hiconga))

% A stroke on the low drum has its stem up, and every other one down.
#(define (kudum-stem-direction stem)
   (let ((heads (ly:grob-array->list (ly:grob-object stem 'note-heads))))
     (if (every (lambda (head) (positive? (ly:grob-property head 'staff-position))) heads)
         UP
         DOWN)))

% A staff with a line for each drum: \new DrumStaff { \kudumstaff \drummode { ... } }
kudumstaff = {
  \set DrumStaff.drumStyleTable =
  #(alist->hash-table '((loconga default #f 4) (hiconga default #f -4)))
  \clef percussion
  \override Staff.StaffSymbol.line-positions = #'(4 -4)
  \override Staff.TimeSignature.break-visibility = #end-of-line-invisible
  \override NoteHead.font-size = #-1
  \override Stem.length = #7
  \override Stem.direction = #kudum-stem-direction
  \autoBeamOff
}

% Goes after \kudumstaff, to leave the syllables out.
noSyllables = \omit TextScript
