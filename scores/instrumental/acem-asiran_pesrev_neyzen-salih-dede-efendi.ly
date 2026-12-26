\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

Teslim = \relative c' {
  d'4 c8 d c4 bfk
  bfk8 a a g f4 bfk4~ bfk8 a16 bfk c8 bfk a4 g8 a g8. f16 e8 f e4 g8 e f4.
}

HaneOne = \relative c' {
  \Hane "I." ""
  f'4. e8 f4 g8 a g8. f16 e8 f e4 d4~ d e8 f e4 d4
  e8 d c8 bfc c2 d8 e d c d4 a'16 g a8 g8 f e8 f e4 g16 f g8 f2 c4 f4
  f8 g f e e f e d e d c bfc c4 d4~ \Teslim g8 f4 g |
}

HaneTwo = \relative c' {
  \Hane "II." ""
  g''8. f16 e8 f e4 f g2 g8 afb g f g afb16 bfc afb8 g g f f e
  f4. afb8 g4 afb afb8 bfc afb g g afb g f f g f e e f e dfb dfb16 c dfb e dfb8 c c2
  r4 bfc8 c dfb e dfb c c dfb c bfc c4 d4~ \Teslim a'8 g4 a |
}

HaneThree = \relative c' {
  \Hane "III." ""
  g''4 a a g8 bfk a g f e f8. e16 d8 cb d4 c'8 bfc d4 c8 bfc
  c8. bfc16 a4~ a a8 a a bfk a g g8. f16 e8 f e d d cb d2 r4 d8 d d e d cb
  cb d cb bfb bfb16 a bfb cb bfb8 a a4. c8 bfc4 c \Teslim bfk'8 a4 bfk |
}

HaneFour = \relative c' {
  \Hane "IV." ""
  a''4 bfk bfk8 c bfk a bfk8. a16 g8 a g4 f4~ f g8 a g4 f
  g8 a g a a2 f8 g a bfk a4 g8 a g f f e e d d cb d2. f4
  f8 g f e e f e d e d c bfc c4 d4~ \Teslim c,8 d e f4-\MyRehearse #'(-2.0 . -2.0) "(Fine)" |
}

BarlinesForm = {
  \repeat unfold 4 { \dottedBars 1 3,2,2,3,2,2 }
}

TheBreaks = {
  \autoLineBreaksOff
  \repeat unfold 4 { s1*3 \break s1*4 \break s1*3 \break s1*4 \break }
}

MelodyForm = {
  \DevriKebirFourteenOne
  \key f \acemasiran
  \HaneOne \bar "||"
  \HaneTwo \bar "||"
  \HaneThree \bar "||"
  \HaneFour \bar "|."
}

% The usul, once under the first cycle.
% Kantemir's pattern, in notes eight times as long.
UsulKantemir = { \shiftDurations #-3 #0 \DevriKebirKantemir }

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\AcemAsiranText \PesrevText}
  titleLC = \markup {\AcemAsiranTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {""}
  composername = \NeyzenDedeSalihEfendi
  composerdate = \NeyzenDedeSalihEfendiDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \MuzaafDevriKebirText}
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
      \new DrumStaff { \kudumstaff \UsulKantemir }
      \new DrumStaff { \kudumstaff \MuzaafDevriKebirVelveleTwo }
    >>
    \layout {
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/16) }
    }
  }
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%
