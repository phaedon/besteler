%% How the melody looks: staff style, tuplets, repeats, signs and text over the staff.
%%
%% By Adam Good, 2007.

\version "2.26.0"

%%%%%%%%%% Staff style

% Every score starts its melody with this.
StaffOverides = {
  % The key and time signature aren't announced at the end of the line before, and
  % natural signs don't cancel the old key.
  \set Staff.explicitKeySignatureVisibility = #end-of-line-invisible
  \set Staff.printKeyCancellation = ##f
  \set Staff.extraNatural = ##f
  \override Staff.TimeSignature.break-visibility = #end-of-line-invisible

  % The space after a barline, by what follows it.
  \override Score.BarLine.space-alist = #'(
    (time-signature . (extra-space . 0.75))
    (custos . (minimum-space . 2.0))
    (clef . (minimum-space . 1.0))
    (key-signature . (extra-space . 1.0))
    (key-cancellation . (extra-space . 1.0))
    (first-note . (fixed-space . 1.3))
    (next-note . (semi-fixed-space . 1.8))
    (right-edge . (extra-space . 0.0))
  )

  \override NoteHead.font-size = #-1
  \override BreathingSign.Y-offset = #3
  \override TupletBracket.bracket-visibility = ##t
  \override Score.VoltaBracket.font-name = "C059"
  \override Score.VoltaBracket.font-size = #-1

  % Section names, such as "Teslim", start above the clef.
  \override Score.RehearsalMark.break-align-symbols = #'(clef)
  \override Score.RehearsalMark.self-alignment-X = #LEFT
  \override Score.RehearsalMark.X-offset = #1.3
  \override Score.RehearsalMark.font-size = #-0.1
}

%%%%%%%%%% Tuplets

% Brackets above the staff, one for each quarter note. Goes before a \tuplet.
TupletString = { \tupletSpan 4 \tupletUp }

% The same, with one for each eighth note.
TupletStringSixteenths = { \tupletSpan 8 \tupletUp }

% Triplets, with a bracket for each quarter: \Triplet { c8 d e }
Triplet =
#(define-music-function (music) (ly:music?)
   #{ \tupletSpan 4 \tupletUp \tuplet 3/2 $music #})

% Triplets, with a bracket for each eighth: \TripletSixteen { c16 d e }
TripletSixteen =
#(define-music-function (music) (ly:music?)
   #{ \tupletSpan 8 \tupletUp \tuplet 3/2 $music #})

%%%%%%%%%% Endings

% Starts an ending with any text over it, such as "1." or "II. Hâneye".
MyVolta =
#(define-music-function (text) (markup?)
   #{ \set Score.repeatCommands = #`((volta ,text)) #})

% The same, for an ending that directly follows another: closes that one first.
MyVoltaNext =
#(define-music-function (text) (markup?)
   #{ \set Score.repeatCommands = #`((volta #f) (volta ,text)) #})

MyVoltaOff = { \set Score.repeatCommands = #'((volta #f)) }

%%%%%%%%%% Section names, segno and coda

% A mark above the clef, at the start of a section.
markAtClef =
#(define-music-function (offset text) (number-pair? markup?)
   #{
     \once \override Score.RehearsalMark.X-offset = #(car offset)
     \once \override Score.RehearsalMark.Y-offset = #(cdr offset)
     \once \override Score.RehearsalMark.font-size = 0
     \mark $text
   #})

% The number of a hâne, with any text after it: \Hane "IV." \SenginSemaiText
Hane =
#(define-music-function (number text) (string? string?)
   #{ \markAtClef #'(2 . 1) \markup \raise #4.5 \italic { $number \HaneText $text } #})

% The same, without the word "Hâne": \HaneNoText "Taksim" ""
HaneNoText =
#(define-music-function (name text) (string? string?)
   #{ \markAtClef #'(2 . 1) \markup \raise #4.5 \italic { $name $text } #})

% A sign with two texts after it.
signAtClef =
#(define-music-function (sign offset name instruction)
   (string? number-pair? string? string?)
   #{
     \markAtClef $offset \markup {
       \raise #1 \normalsize \musicglyph $sign
       \raise #0.5 \italic { \hspace #0.2 $name \hspace #0.2 $instruction }
     }
   #})

% At the start of a section: \CustomSegno "Teslim" ""
CustomSegno = \signAtClef "scripts.segno" #'(2 . 1) \etc
CustomCoda = \signAtClef "scripts.coda" #'(0 . 2) \etc

% Above the staff, where the music jumps to the coda and where the coda starts.
MyCoda = \mark \markup \musicglyph "scripts.coda"

% Over a note, moved by a pair of distances: d4-\MySegno #'(1 . 0)
MySegno =
#(define-event-function (offset) (number-pair?)
   #{ ^\markup { \hspace #0 \translate $offset \musicglyph "scripts.segno" } #})

%%%%%%%%%% Text

% Small italic text by a note, moved by a pair of distances: d4-\MyRehearse #'(0 . 0) "Fine"
MyRehearse =
#(define-event-function (offset text) (number-pair? string?)
   #{ -\markup { \hspace #0 \translate $offset \italic \fontsize #-1 $text } #})

% Italic text above the staff, where a tempo mark would be.
MessageMU =
#(define-music-function (text) (string?)
   #{ \tempo \markup \override #'(font-series . normal) \italic $text #})

% A dashed line with a text at its start, for passages such as "(SAZ)". The passage itself
% is marked with \startTextSpan and \stopTextSpan.
spanText =
#(define-music-function (direction hook padding text)
   (ly:dir? number? number? string?)
   #{
     \override TextSpanner.direction = $direction
     \once \override TextSpanner.style = #'dashed-line
     \once \override TextSpanner.font-shape = #'italic
     \once \override TextSpanner.bound-details.left.text = \markup \small $text
     \once \override TextSpanner.bound-details.left.stencil-align-dir-y =
       #(if (= direction DOWN) CENTER #f)
     \once \override TextSpanner.bound-details.left.padding = #-0.7
     \once \override TextSpanner.bound-details.right.text =
       \markup \draw-line #(cons 0 hook)
     \once \override TextSpanner.bound-details.right.padding = $padding
   #})

SpanTextUp = \spanText #UP #-2 #-1.5 \etc
SpanTextDown = \spanText #DOWN #1 #-1 \etc

%%%%%%%%%% Skips and line breaks

% A number of whole notes of empty music.
MySkip =
#(define-music-function (count) (integer?)
   #{ \repeat unfold $count { \skip 1 } #})

% Scores choose one of each pair, to turn all their breaks after an usul or a section on
% or off in one place.
breakUsulOn = \break
breakUsulOff = {}
breakSectionOn = { \break }
breakSectionOff = {}
