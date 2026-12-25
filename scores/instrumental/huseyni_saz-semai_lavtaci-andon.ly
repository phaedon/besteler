\version "2.24.4"

\include "turkish-makam.ly"
\include "turkish-makam-ADAM_LAYOUT.ly"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

HaneOne = \relative c' {
  \Hane "I." ""
  a'4 g'16 fb e8. d16 d c d e c d c8 bfc
  
  a16 bfc a8 bfc c16 d c8 d16 e d8 e4 fb8
  d4 a'8 a16 g fb e fb8 g a8. b16 a16 g
  g4 g16 fb fb8. e16 e g fb e e4 r8
}

Teslim = \relative c' {
  \CustomSegno "Teslim" ""
  a'8 e' e f16. e32 d16 e d8 c d e fb
  g4 f16 e e8. d16 f16. e32 d16 e d4 c16 d
  e4 d16 c c8. bfc16 d c d c bfc8. a16 g8
  d'4 c16 bfc bfc8. a16 a c bfc a a4 r8-\MyRehearse #'(-2.0 . -2.0) "(Fine)"
}

HaneTwo = \relative c' {
  \Hane "II." ""
  g'8 a a a16 g' fb g e g fb a e8. d16 e32 d c16
  d8. c16 e16 d c8. bfc16 d c bfc a a4 r8
  g'8 fb e fb g a b a16 g fb e d8
  a'4 g16 fb fb8. e16 g8 fb16 e e4  r8-\MySegno #'(-0.0 . -0.0)
}

HaneThree = \relative c' {
  \Hane "III." ""
  a'4 a'16 b a g fb e fb8 a g fb16 e d8
  e fb g a b16 a a g fb a g4 fb8
  g a bfc c bfc16 a a g fb e fb4 e8
  a4 gb16 fc fc4~ fc8 fc16 e e4  r8-\MySegno #'(-0.0 . -0.0)
}

HaneFour = \relative c' {
  \Hane "IV." \SenginSemaiText
  a'8.  a16 \tupletUp \times 2/3 {c8 bfc c} a8. a16 \tupletUp \times 2/3 {g'8 fb a} e4~ e8. d16
  \tupletUp \times 2/3 {g8 fb g} \tupletUp \times 2/3 {e8 fb g} e8. d16
  \tupletUp \times 2/3 {d8 c e} d4. r8 e8. fb16 \tupletUp \times 2/3 {g8 a b} a8. g16
  \tupletUp \times 2/3 {fb8 e fb} a8. g16 \tupletUp \times 2/3 {fb8 e d}
  a'8. a16 \tupletUp \times 2/3 {a8 g fb} fb8. e16
  \tupletUp \times 2/3 {g8 fb e} e4. r8-\MyRehearse #'(-6.0 . -2.0) "D.S. al fine"
}

BarlinesForm = { }

TheBreaks = { }

MelodyForm = {
  \time 10/8 \AksakSemaiUsul
  \key a \huseyni
  \HaneOne \bar "||" \break
  \Teslim \bar "|." \break
  \HaneTwo \bar "||" \break
  \HaneThree \bar "||" \break
  \time 6/4 \SenginSemaiUsul
  \HaneFour \bar "||" \break
}

LyricsOne = \new Lyrics \lyricsto "MelodyForm" { _ }
LyricsTwo = \new Lyrics \lyricsto "MelodyForm" { _ }
LyricsThree = \new Lyrics \lyricsto "MelodyForm" { _ }
LyricsPrint = \markup { }

usulcreate = {
  %{  \AksakSemaiPattern \break
      \SenginSemaiPattern%}
}

MelodyFormMidi = {
  \time 10/8 \AksakSemaiUsul
  \key a \huseyni
  \tempo 4=60
  \HaneOne
  \Teslim
  \HaneTwo
  \Teslim
  \HaneThree
  \Teslim

  \time 6/4 \SenginSemaiUsul
  \tempo 4=70
  \HaneFour

  \time 10/8 \AksakSemaiUsul
  \tempo 4=60
  \Teslim
}

UsulFormMidi = {
  %{  \repeat unfold 24 { \AksakSemaiPatternMidi }
      \repeat unfold 4 { \SenginSemaiPatternMidi }
      \repeat unfold 4 { \AksakSemaiPatternMidi }%}
}

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\HuseyniText \SazSemaisiText}
  titleLC = \markup {\HuseyniTextLC \SazSemaisiTextLC}
  formUC = \SazSemaisiText
  formLC = \SazSemaisiTextLC
  subtitleText = \markup {""}
  composername = \LavtaciAndon
  composerdate = \LavtaciAndonDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AksakSemaiText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
  tagline = \markup {""}
  copyright = \markup {\italic {"A.Good" - \CRdate -} }
}

\paper {
  ragged-last-bottom = ##f %t is default
  %between-system-padding = 4\mm %4\mm is default
  %between-system-space = 20\mm %20\mm is default
  %%%%%system-system-spacing #'basic-distance = #14
  
  %system-system-spacing.basic-distance = #7
}

\book {
  \score {
    <<
      \new Staff <<
        \new Voice = "BarlinesForm" <<
          \BarlinesForm
        >>
        \new Voice = "BreaksForm" <<
          \TheBreaks
        >>
        \new Voice = "MelodyForm" \transpose g g <<
          \StaffOverides
          \MelodyForm
        >>
        \new Lyrics \lyricsto "MelodyForm" \LyricsOne \LyricsTwo \LyricsThree
      >>
      %\new DrumStaff << \kudumstaff \UsulForm >>
    >>
    \layout {
      \MyLayout
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1 32) }
      \context { \Score \remove "Bar_number_engraver" }
    }
    %\midi {}
  }
  %{ \LyricsPrint %}
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%
