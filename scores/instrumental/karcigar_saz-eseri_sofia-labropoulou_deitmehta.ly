\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

% The source has segno and coda signs for the jumps. Here they're in words, at the end of
% the line that they start from.
SectionName =
#(define-music-function (name) (string?)
   #{ \mark \markup \box \bold \fontsize #1 $name #})

JumpText =
#(define-music-function (text) (markup?)
   #{
     \once \override Score.TextMark.padding = #1.2
     \textEndMark \markup \box \bold \fontsize #-0.5 $text
   #})

% The four bars after sections A and C.
riff = \relative c' {
  g'4 a d a8 a4 |
  g8 g a4 d a4. |
}

sectionA = \relative c' {
  \SectionName "A"
  % Source page 1
  r4 c'8 d d c d c bfc |
  c8. bfc16 a8 bfc c bfc c bfc a |
  a4 c8 d d c d c bfc |
  c8. bfc16 a8 bfc c bfc c bfc a | \bar "||"
  \riff
  \riff \bar "||"
}

% The double barlines inside this passage are where the source has them.
sectionAend = \relative c' {
  r4 d'8 e e4 f8 e d | \bar "||"
  e4 e8 a e4 efb8 d c |
  c8 bfc c bfc d bfc bfc a g |
  a4 d8 e e4 f8 e d | \bar "||"
  e4 e8 a e4 efb8 d c |
  c8 bfc c bfc d bfc bfc a g | \bar ".|:-||"
}

sectionB = \relative c' {
  \SectionName "B"
  \repeat volta 2 {
    a'4 fb8 g a bfc c bfc a |
    a4~ a8 g fb e g16 a g fb e fb |
    d4 fb8 g a bfc c bfc a |
    a4~ a8 d a4 a8 a4 |
  }
}

sectionC = \relative c' {
  \SectionName "C"
  \repeat volta 2 {
    r4 c'8 d d4 d8 c bfc |
    c4 r8 g a bfc c4. |
    r4 bfc8 c c4 c8 bfc a |
    bfc4 r8 fb g a bfc4. |
    r4 g8 a bfc a c bfc a |
    a4 r8 a c d e d c |
    c4~ c8 bfc c bfc d bfc a |
    a4~ a8 d a4 a4. |
  }
  % The bracket that comes next would hide the repeat sign.
  \bar ":|."
  \JumpText "2nd time through A–C: skip to D"
}

backToA = {
  \MyVolta \markup "1st time through A–C"
  \riff
  \riff
  \MyVoltaOff \bar ".|:-||"
  \JumpText "Back to A"
}

sectionD = \relative c' {
  \SectionName "D"
  \repeat volta 2 {
    r4 fb'8 g a4 r8 a4 |
    a8. c16 bfc8 a a g bfb a g |
    a4 fb8 g a4 g8 fb e |
    g16 a g fb e8 fb16 g fb efb d c d4. |
    r4 bfc8 c d4 efb8 d c |
    d4 r8 a bfc c d4. |
    r4 c8 bfc c bfc d bfc a |
    a4. d8 a4 a4. |
  }
}

sectionE = \relative c' {
  \SectionName "E"
  \repeat volta 2 {
    c''16 d c bfc a bfc c d c bfc a g a8 a4 |
    a16 bfb a g fb g fb efb d efb d c d4. |
    r4 bfc8 c d4 efb8 d c |
    d16 efb fb g a bfb a g fb efb d c d4. |
    r4 c8 bfc c bfc d bfc a |
    % The source also has a coda sign over the barline before this bar.
    a4. d8 a4 a4. |
  }
  \JumpText "Last time: Fine"
}

taksim = \relative c' {
  \repeat volta 2 { \riff }
  \SectionName "Taksim"
  \repeat volta 2 {
    g'4 a g a8 a4 |
    g8 g a4 g a4. |
  }
  \JumpText "After the taksim: back to E"
}

BarlinesForm = { \repeat unfold 48 { \AksakBars } }

TheBreaks = {
  % sectionA
  \repeat unfold 2 { s8*9*4 \break }
  % sectionAend
  \repeat unfold 2 { s8*9*3 \break }
  % sectionB
  s8*9*4 \break
  % sectionC
  \repeat unfold 2 { s8*9*4 \break }
  % backToA
  s8*9*4 \pageBreak
  % sectionD
  \repeat unfold 2 { s8*9*2 \break }
  s8*9*4 \break
  % sectionE
  \repeat unfold 3 { s8*9*2 \break }
  % taksim
  s8*9*2 \break
  s8*9*2
}

MelodyForm = {
  \Aksak
  % The last three eighths are beamed together, as in the source.
  \set Timing.beatStructure = 2,2,2,3
  \key a \karcigar
  \sectionA
  \sectionAend
  \sectionB
  \sectionC
  \backToA
  \sectionD
  \sectionE
  \taksim
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\KarcigarText \SazEseriText}
  titleLC = \markup {\KarcigarTextLC \SazEseriTextLC}
  formUC = \SazEseriText
  formLC = \SazEseriTextLC
  subtitleText = \markup {"D.E.I.T.M.E.H.T.A."}
  composername = \markup {\MuzikText \SofiaLabropoulou}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AksakText}
  tempopiece = \markup \concat {\fontsize #-3 \note {8} #UP " = 280"}
  musicsource = \markup {""}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 25, 2026"}
  copyright = \markup \center-column {
    "© Sofia Labropoulou. Free to download, print and perform with credit."
    "Recording, arranging and publishing require written permission from the composer."
  }
}

\paper {
  ragged-last-bottom = ##f %t is default
  system-system-spacing.basic-distance = #14
  markup-system-spacing.padding = #2
  score-system-spacing =
  #'((basic-distance . 12)
     (minimum-distance . 6)
     (padding . 1)
     (stretchability . 12))
}

\book {
  \score {
    \new Staff <<
      \new Voice = "BarlinesForm" { \BarlinesForm }
      \new Voice = "BreaksForm" { \TheBreaks }
      \new Voice = "MelodyForm" { \StaffOverides \MelodyForm }
    >>
    \layout {
      ragged-right=##f
    }
  }
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%
