\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

haneone = \relative c' {
  \mark \markup {"I." \HaneText}
  g''4 a a2 a8 bfc c bfc a4 g8 fb e fb16 g fb e d8 fb g a bfc g4 a4~ a bfc8 c bfc8. a16 g8 a g4 c bfc8. d16 c8 bfc a8. c16 bfc8 a a16 g fb e fb8 g fb g fb e e16 d d cb d8 e d2 c'2 c16 bfc c d c8 bfc bfc16 a bfc c bfc8 a a16 g a bfc a8 g g16 fb e8 fb g fb g fb e r8 d4 e8 d8. c16 bfc8 d c d c bfc fb'16 g a4 g16 fb fb8. e16 d4 e8 f e d cb4 d4~ d e16 d e8 d e16 fb a16 g f16 e e d d cb d4
}

teslim = \relative c' {
  \CustomSegno "Teslim" ""
  g''4 a a8 c bfc a a g4 fb8 a16 g fb e d4 e8 fb g4~ g f8 e a4 g8 f e8. d16 c8 d e g f4 r8 a8 g f f e4 d8 e8. d16 c8 b d c b a c8. b16 a8 gb
}

teslimfirstending = \relative c' {
  a'8 b c d e fb g a
}

teslimsecondending = \relative c' {
  a'4 b16 a b8 a2-\MyRehearse #'(-2.0 . -2.0) "(Fine)"
}

hanetwo = \relative c' {
  \mark \markup {"II." \HaneText}
  fb'2 g16 a g fb g4 a16 bfc a g a4 r8 c bfc a bfc16 a g fb e4 fb8 g a bfc g4 a4~ a bfc4 r8 e,16 fb g a bfc c bfc a a g a4 r8 d,16 e fb g a bfc a g g fb g4 r8 cb,16 d e fb g a g fb e g fb4 a16 g f f e d d cb d2 r8 fb4 a8 a16 g g fb g4 r8 e4 g8 g16 f f e f4 r8 d4 f8 e f16 g e8 d d8. c16 b8 d c d16 e d f e d c8 d c b fb'16 g a4 g16 fb fb8. e16 d4 e8 f e8. d16 cb4 d4~ d e16 d e8 d8 e16 fb a g f e e d d cb d4-\MySegno #'(-0.0 . -0.0)
}

hanethree = \relative c' {
  \mark \markup {"III." \HaneText}
  g'4 a a bfc c8 d bfc c d e c d e fb d e fb g e fb g a fb g a2 g4 a4~ a g8 fb g4. c8 bfc d c bfc a4. c8 bfc c d e c4 d4~ d r4 c4 d4~ d c8 d e f e d c8 bfc16 a bfc8 c bfc8. d16 c4~ c bfc8 c d e d c bfc16 a g8 a bfc a4 bfc4~ bfc a8 bfc c d c bfc bfc a g fb g4. c8 bfc d c bfc a16 bfc c4 bfc16 a a4. r8-\MySegno #'(-0.0 . -0.0)
}

hanefourA = \relative c' {
  \mark \markup {"IV." \HaneText}
  c'2 e4 g f2 r8 a g f f8 e4 d8 d c4 b8 c8. e16 d8 c b16 c a b g4 c2 e4 g f2 r8 a g f f e4 db8 e4 f8 fb
}

hanefourAfirstending = \relative c' {
  g''4. g16 a g f e d c b a g
}

hanefourAsecondending = \relative c' {
  g''4. a16 b c4 r4
}

hanefourB = \relative c' {
  c''2. b4 a2 g4. d16 e f4 e d cb8 e d2 r8 e16 fb e8 fb g2 c,2 b2 a4 gb
}

hanefourBfirstending = \relative c' {
  a'8 c b d c e d fb e g fb a g bfc a bfc
}

hanefourBsecondending = \relative c' {
  r8 a'4 b8 c b a gb
  %\nibar "dashed"
  a [b] c [d] e [fb] g [a8]-\MyRehearse #'(-7.0 . -2.0) "D.S. al fine"
}

BarlinesForm = {
  \MuhammesBars
  \MuhammesBars
  \MuhammesBars s1
  \MuhammesBars
  \MuhammesBars
  \MuhammesBars
  \MuhammesBars
  \MuhammesBars
  s1 \bar "||"
  \MuhammesBars
  s1 \bar "!"
  %\repeat unfold 4 { \MuhammesBars }
  %\MuhammesBars s1
  %\MuhammesBars %s1 s1
}

TheBreaks = { }

MelodyForm = {
  \Muhammes
  \key a \tahirbuselik
  \haneone \SectionBreak
  \repeat volta 2 { \teslim }
  \alternative {
    {\teslimfirstending \bar ":|."}
    {\teslimsecondending \bar "|."}
  }  \SectionBreak

  \hanetwo \bar "||" \SectionBreak
  \hanethree \bar ".|:-||" \SectionBreak

  \repeat volta 2 { \hanefourA }
  \alternative {
    {\hanefourAfirstending \bar ":|."}
    {\hanefourAsecondending \bar ".|:-||"}
  } \SectionBreak

  \repeat volta 2 { \hanefourB }
  \alternative {
    {\hanefourBfirstending \bar ":|."}
    {\hanefourBsecondending \bar "||"}
  }
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = {
  %\muhammesPattern
}

MelodyFormMidi = {
  \Muhammes
  \key a \tahirbuselik
  \tempo 4=70
  \haneone
  \teslim
  \teslimfirstending
  \teslimsecondending
  \hanetwo
  \teslim
  \teslimfirstending
  \teslimsecondending
  \hanethree
  \teslim
  \teslimfirstending
  \teslimsecondending
  \hanefourA
  \hanefourAfirstending
  \hanefourAsecondending
  \hanefourB
  \hanefourBfirstending
  \hanefourBsecondending
  \teslim
  \teslimfirstending
  \teslimsecondending
}

UsulFormMidi = \repeat unfold 8 {
  %\muhammesPatternMidi
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\TahirBuselikText \PesrevText}
  titleLC = \markup {\TahirBuselikTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {""}
  composername = \markup {\MuzikText \KemaniRizaEfendi \KemaniRizaEfendiDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \MuhammesText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
}

\paper {
  ragged-last-bottom = ##t %t is default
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
