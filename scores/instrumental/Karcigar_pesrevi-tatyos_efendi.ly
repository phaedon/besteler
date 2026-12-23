\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

haneone = \relative c' {
  \mark \markup {"I." \HaneText}
  c'4 d d8 efb16 fb efb d c8 d8. c16 bfc8 c d efb fb g16 a fb8
  efb d c fb16 efb d8~ d c8 c8. bfc16 bfc8. a16 a4. c8 bfc8. a16 g4 d'8. c16
  bfc8 c a4 bfc8 c d efb d g g16 fb8 efb16 fb efb efb d d8. e16 d c bfc a g8.
  a16 bfc8 c  d16 c bfc c d4 efb16 fb g8~ g a8 fb8. efb16 d8 c d16 efb fb8~ fb
  g8 efb8. d16 c4 d8. efb16 fb8 g a bfk8~ bfk bfk16 a a g g fb g4 bfk16 a g fb
  efb d c8 d8. c16 fb8 efb16 d d8. c16 efb d c bfc c8 d c bfc a16 bfc a bfc c8
  bfc16 a g8. a16 bfc8 c d c fb16 efb d c c8. bfc16 bfc c bfc a a bfc c d e4
}

teslim = \relative c' {
  \CustomSegno "Teslim" ""
  d'8 e4 a8 efc8. d16 efb d c8 d16 efb d efb g fb efb fb d8. g16 fb
  g a8 fb16 g a8~ a a16 e efc8. d16 g fb efb d c8. bfc16 bfc c bfc a a8 d16 e d
  c bfc a g8 d'4 bfc16 d c bfc a c bfc a g8 r8 a4 bfc8 c8 d16 efb g fb efb d d8
  c8~ c c16 bfc bfc8. a16 a c bfc a
}

Haneyetwo = \relative c' {
  \MyVolta \markup {"II. Hâneye ve Karar"}
  a'4. e'16 f e d c bfc a4-\MyRehearse #'(-2.0 . -2.0) "(Fine)"
}

Haneyethree = \relative c' {
  \MyVoltaNext \markup {"III." \HaneyeText}
  a'4. g'8 fb a g4
}

Haneyefour = \relative c' {
  \MyVoltaNext \markup {"IV." \HaneyeText}
  a'4. g'8 fb g a4
}

karar = \relative c' {
  \MyVoltaNext \markup {"Karar"}
  a'2.
  r4-\MyRehearse #'(-2.0 . -2.0) "(Fine)" \MyVoltaOff
}

hanetwo = \relative c' {
  \mark \markup {"II." \HaneText}
  g'4 a a d8 e e4 e16 g fb g e4 \tupletUp \tuplet 3/2 {g8 fb g}
  e8 f d e c8. bfc16 a4 r8 g'8~ g g16 fb fb8. e16 d4 d8. e16 fb8 g a16 g fb g a4
  g8 a fb a g8. fb16 e4 e8 f e g f8. e16 d4 d8 e d f efc8. d16 c4 d8 efb16 fb
  efb d c8 g'4. fb8 fb16 g fb efb efb fb efb d d c c bfc c4 d8. efb16 fb8 g a
  bfk8~ bfk bfk16 a a g g fb g4 bfk16 a g fb efb d c8 d8. c16 fb8 efb16 d d8.
  c16 efb d c bfc c8 d c bfc a16 bfc a bfc c8 bfc16 a g8. a16 bfc8 c d c fb16
  efb d c c8. bfc16 bfc c bfc a a bfc c d e4-\MySegno #'(-0.0 . -0.0)
  
}

hanethree = \relative c' {
  \mark \markup {"III." \HaneText}
  r4 fb'8 g g2 g8 a g fb e fb g4 c,8 g'4 a8 g8. f16 efc8 g f g16
  a g f efc8 g16 f efc db efc8 f efc4 c8. db16 efc8 f g a g c4 bfk16 a a g g fb
  g4 fb16 g a4 g16 fb g f efc db efc4 c8. db16 efc8 f efc g f efc efc8. db16 c8
  g' fb16 g a8~ a g16 fb fb efb efb d d c c bfc c4 r d8. efb16 fb g a g fb8.
  efb16 fb efb efb d d4. a'8 g16 a g fb efb d c8 d8. c16 fb8 efb16 d d8. c16 efb
  d c bfc c8 d c bfc a16 bfc a bfc c8 bfc16 a g8. a16 bfc8 c d c fb16 efb d c
  c8. bfc16 bfc c bfc a a bfc c d e4-\MySegno #'(-0.0 . -0.0)
  
}

hanefour = \relative c' {
  \mark \markup {"IV." \HaneText}
  r4 fb'8 g a4. c8 c8. bfk16 bfk8. a16 a8. g16 g8. fb16 fb8.
  efb16 efb8. d16 g fb efb d c4 c16 d c bfc c a bfc g a4 r g8 bfc4 d8 c8. bfc16
  a4 d8 e4 a8 efc8. d16 c4 bfc16 c d8~ d e8 c8. bfc16 a4 g8 a4 c8 bfc8. a16 g4
  r8 c4 d8 e8. c16 d8. bfc16 c8 g'4 fb16 efb efb d c bfc c4 d8. efb16 fb g a g
  fb8. efb16 fb efb efb d d4. a'8 g16 a g fb efb d c8 d8. c16 fb8 efb16 d d8.
  c16 efb d c bfc c8 d c bfc a16 bfc a bfc c8 bfc16 a g8. a16 bfc8 c d c fb16
  efb d c c8. bfc16 bfc c bfc a a bfc c d
  e4-\MyRehearse #'(-7.0 . -2.0) "D.S. al fine"
}

BarlinesForm = { 
  \repeat unfold 4 { \CifteDuyekBars }
  
  \CifteDuyekBars \CifteDuyekBars
  s1 \bar "||" s1 \bar "||" s1 \bar "||"
  
  \repeat unfold 4 { \CifteDuyekBars }
  \repeat unfold 4 { \CifteDuyekBars }
  \repeat unfold 4 { \CifteDuyekBars } }

TheBreaks = { }

MelodyForm = { 
  \CifteDuyek
  \key a \karcigar
  \haneone \bar "||" \SectionBreak
  \teslim
  \Haneyetwo \bar "|."
  \Haneyethree \bar "|."
  \Haneyefour \bar "|."
  \karar \bar "|." \SectionBreak
  \hanetwo \bar "||" \SectionBreak
  \hanethree \bar "||" \SectionBreak
  \hanefour \bar "||"
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = { %\cifteduyekPattern
}

MelodyFormMidi = {
  \CifteDuyek
  \key a \karcigar
  \tempo 4=70
  \haneone
  \teslim
  \Haneyetwo
  \hanetwo
  \teslim
  \Haneyethree
  \hanethree
  \teslim
  \Haneyefour
  \hanefour
  \teslim
  \Haneyetwo
}

UsulFormMidi = \repeat unfold 24 { %\cifteduyekPatternMidi
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\KarcigarText \PesrevText}
  titleLC = \markup {\KarcigarTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {""}
  composername = \markup {\MuzikText \KemaniTatyosEfendi \KemaniTatyosEfendiDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \CifteDuyekText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
}

\paper {
  ragged-last-bottom = ##f %t is default
  system-system-spacing.basic-distance = #14
  score-system-spacing =
  #'((basic-distance . 12)
     (minimum-distance . 6)
     (padding . 1)
     (stretchability . 12))
}

\book {
  \score {
    \new Staff  <<
      \new Voice = "BarlinesForm" { \BarlinesForm }
      \new Voice = "TheBreaks" { \TheBreaks }
      \new Voice = "MelodyForm" {
        \transpose g g { \StaffOverides \MelodyForm }
      }
      \LyricsOne \LyricsTwo \LyricsThree
    >>
    \layout { 
      ragged-right=##f
      \context { \Score \remove "Bar_number_engraver" } 
      \context { \Lyrics \override LyricText.font-size = #-0.5 }
    }
  }
%{  \LyricsPrint%}
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%
