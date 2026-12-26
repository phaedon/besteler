\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

HaneOne = \relative c' {
  \Hane "I." ""
  d'4 c d8 e f16 g e d d4. e8 d e d c r8 d c bfc c8. bfc16 c8 d r8 d16 f e8 d d c16 bfc a4
  a8. a'16 g8 f e8. g16 f8 e d8. f16 e8 d d c4 bfc8~ bfc c4 d8 d4 efb8 d g8. fb16 efb8. d16 d4 r4 |
  r8 d4 a'8 g f e g f8. e16 d8 f e d c bfc~ bfc d4 e8 d e d c c [d] c bfc a8. bfc16 c4
  r8 c4 bfc8 c [bfc] c d16 f e8 d c bfc a4 g g8 [e'] d c c [bfc] bfc8. a16 a8. bfc16 c8 d e g f4 |
}

Teslim = \relative c' {
  \CustomSegno "Teslim" ""
  r8 f'4 e8 f g f e f a g f e8. d16 c4 r8 e4 d8 e f e d d c4 bfc8 d4 c
  r8 g'4 fb8 g a g f f e e d d c bfc a a f'4 f16 e e8. d16 d8. c16 d4. c8 bfc c d4 |
  g,8 d'4 c8 d8. c16 d8 e r8 c4 bfc8 c8. bfc16 c8 d r8 bfc4 a8 bfc8. a16 bfc8 c16 bfc a8 f'16 e d e d c bfc c bfc16 a g4
  g8 f'4 e8 f e f g a g f e r8 d16 e d8 c bfc8 c16 bfc c8 d16 f e8 d c bfc a8. e'16 d8 c16 bfc a4 r4-\MyRehearse #'(-2.0 . -2.0) "(Fine)" |
}

HaneTwo = \relative c' {
  \Hane "II." ""
  d'4 c bfc a a16 c bfc a bfc8 c d2 d4 e8. d16 c4 d8. c16 bfc8. d16 c8. bfc16 bfc8 \slashedGrace c8 bfc16 a a4
  r8 a4 f'8 f4 e g f a g8 f16 e d4 c8 bfc a4 g a bfc8 c d2 |
  r8 d4 e8 e4 d e8. d16 d f e d d4 c r8 c4 e8 d4 c c8 bfc a g e'4 d~
  d8 d4 a'8 a4 g c bfc8 a g f e d d e d c c [bfc] bfc8. a16 a8. bfc16 c8 d e g f4-\MySegno #'(-0.0 . -0.0) |
}

HaneThree = \relative c' {
  \Hane "III." ""
  a''4 g fb g a8. g16 c8 bfc16 a a2 g4 fb efb d c bfc8 a d2
  a'4 g g8. f16 e4 g f f8. e16 d4 f e e8. d16 c4 d c8 bfc d2 |
  r8 g4 fb8 g4 a a8 c bfc a g4 f8 e f4 e8 f a g f e e d d c d2
  r8 c4 bfc8 a4 f' e8 f e a g f e d r8 e8 d c c bfc bfc a a8. bfc16 c8 d e g f4-\MySegno #'(-0.0 . -0.0) |
}

HaneFour = \relative c' {
  \Hane "IV." ""
  g'8 a4 g8 a4 bfc8 c d4 c8 bfc e4 d e d8 c d4 c8 bfc d4 c8 bfc c8. bfc16 c4
  r8 a4 f'8 f4 e8 f a g f e efb8. d16 c4 d8 a' g fb fb efb efb d d4 c8 bfc d2~ |
  d8 d c bfc a4 f' e8 f e a g f e d d d4 e8 d8 \slashedGrace e8 d16 c bfc8 d c4 bfc a8. bfc16 c4
  r8 f4 e8 f e f g a g f e e [d] d c16 bfc bfc8 e d8 c c [bfc] bfc8. a16 a8. bfc16 c8 d e g f4-\MyRehearse #'(-7.0 . -2.0) "D.S. al fine" |
}

BarlinesForm = {
  \repeat unfold 10 { \dottedBars 2 2,2,2,2,2,2,2,2 }
}

TheBreaks = {
  \autoLineBreaksOff
  \repeat unfold 20 { s1*4 \break }
}

MelodyForm = {
  \HafifTwo
  \key a \beyati
  \HaneOne \bar "||"
  \Teslim \bar "|."
  \HaneTwo \bar "||"
  \HaneThree \bar "||"
  \HaneFour \bar "||"
}

% The usul, once under the first cycle.
% Kantemir's pattern, in notes twice as long.
UsulKantemir = { \shiftDurations #-1 #0 \HafifKantemir }

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\BeyatiText \PesrevText}
  titleLC = \markup {\BeyatiTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {""}
  composername = \SeyfettinOsmanoglu
  composerdate = \SeyfettinOsmanogluDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \HafifText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  scribe = "Adam Good"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
}

\paper {
  ragged-last-bottom = ##f %t is default
}

\book {
  \score {
    <<
      \new Staff <<
        \new Voice = "BarlinesForm" \BarlinesForm
        \new Voice = "BreaksForm" \TheBreaks
        \new Voice = "MelodyForm" <<
          \StaffOverides
          \MelodyForm
        >>
      >>
      \new DrumStaff { \kudumstaff \noSyllables \UsulKantemir }
      \new DrumStaff { \kudumstaff \noSyllables \HafifVelveleTwo }
    >>
    \layout {
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/16) }
    }
  }
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%
