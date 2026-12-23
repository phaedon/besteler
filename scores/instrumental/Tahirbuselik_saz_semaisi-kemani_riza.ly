\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

haneone = \relative c' {
  \mark \markup {"I." \HaneText}
  a''4 a8 a16 bfc c bfc a8 g16 fb fb e d4 fb16 g fb8 e fb16 g fb8 g16 a g8 a4 r8 \break c4 c16 bfc bfc8. a16 bfc a g fb g8 fb e fb16 g fb g e8 a g16 fb a g fb e d4 e8 d8. e16 d c bfc8. c16 d8 e fb g a fb4 d8 e16 f e d f e d cb d4 r8
}

teslim = \relative c' {
  \CustomSegno "Teslim" ""
  g''8 a a a16 bfc c bfc a8 g16 fb a g fb e d8 g4 f16 e a8 g16 f g8 f16 e f e d e c8 d e f f32 [e f g] f16 e e8 e16 d e d c b a8 b c d c16 b a8 c16 b a gb a4
  r8-\MyRehearse #'(-2.0 . -2.0) "(Fine)"
}

hanetwo = \relative c' {
  \mark \markup {"II." \HaneText}
  fb'4 fb16 eb fb4 eb16 fb g a fb4 r8 fb16 g fb8 e fb16 g fb8 g16 a g8 a4 r8 c4 c16 bfc bfc8. a16 bfc a g fb g8 fb e8 fb16 g fb g e8 a8 g16 fb g8 f16 e d4 e8 d8. e16 d c bfc8. c16 d8 e fb g a fb4 d8 e16 f e d f e d cb d4  r8-\MySegno #'(-0.0 . -0.0)
}

hanethree = \relative c' {
  \mark \markup {"III." \HaneText}
  g'4 a8 bfc16 c bfc8 c16 d c8 d16 e d8 e fb g a g fb16 e fb8 g a4 r8 a8 bfc c bfc8. a16 g8 fb g4 d'8 c8. bfc16 a8 bfc8. a16 bfc8 c a4 r8 d4 c8 d4 c8 d e16 f e f d8 c4 bfc8 c4 bfc8 c d16 e d e c8 bfc4 a8 bfc4 a8 bfc c16 d c d bfc8 a4 g8 fb4 c'8 bfc16 a a4  r8-\MySegno #'(-0.0 . -0.0)
}

hanefour = \relative c' {
  \mark \markup {"IV." \HaneText "-" \SenginSemaiText} g'4 c e f8 fb g4. r8 \TupletString \tuplet 3/2 {g8 fb g a8 g f e d e f e d c bfc d c bfc a} g4 c e f8 fb g4. r8 g4 a8 bfc c g a bfc c4 r4 c8. b16 a8 gb a b c a b2 e,8. f16 g8 e f8. e16 d8 f e4 r4 d8. e16 f4 e8. d16 c8 e d8. c16 b8 d c8. b16 a8 c b8. a16 gb8 b a4 r4-\MyRehearse #'(-6.0 . -2.0) "D.S. al fine"
}

BarlinesForm = { }

TheBreaks = { }

MelodyForm = { 
  \AksakSemai
  \key a \tahirbuselik
  \haneone \bar "||" \SectionBreak
  \teslim \bar "|." \SectionBreak
  \hanetwo \bar "||" \SectionBreak
  \hanethree \bar "||" \SectionBreak
  \SenginSemai
  \hanefour \bar "||"
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = { 
%{  \AksakSemaiPattern \break
  \SenginSemaiPattern%}
}

MelodyFormMidi = {
  \AksakSemai
  \key a \tahirbuselik
  \tempo 4=60
  \haneone
  \teslim
  \hanetwo
  \teslim
  \hanethree
  \teslim
  
  \SenginSemai
  \tempo 4=70
  \hanefour
  
  \AksakSemai
  \tempo 4=60
  \teslim
}

UsulFormMidi = {
%{  \repeat unfold 24 { \AksakSemaiPatternMidi }
  \repeat unfold 16 { \SenginSemaiPatternMidi }
  \repeat unfold 4 { \AksakSemaiPatternMidi }%}
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\TahirBuselikText \SazSemaisiText}
  titleLC = \markup {\TahirBuselikTextLC \SazSemaisiTextLC}
  formUC = \SazSemaisiText
  formLC = \SazSemaisiTextLC
  subtitleText = \markup {""}
  composername = \markup {\MuzikText \KemaniRizaEfendi \KemaniRizaEfendiDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AksakSemaiText}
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
