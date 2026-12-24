\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

% Between \Saz and \Soz the instruments play alone, so the notes take no words.
% \Saz goes after the note that carries the last syllable.
Saz = {
  \melisma
  \SpanTextUp "(SAZ)"
}
Soz = \melismaEnd

bilmemKi = \relative c'' {
  % Source page 1
  \repeat volta 2 {
    c8.( d16) d4. |
    efb16.( fb32) efb16( d) d4. |
    efb16( d c bfc c d efb fb d c) |
    c16( bfc) bfc( a) a4. |
    d16( c bfc c d8[ efb fb] |
    g8 a16 bfk a g fb efb d8) |
    a'16( g) g( fb) fb16.( g32 fb16 efb efb d) |
  }
  \alternative {
    { d4 \Saz c8\startTextSpan bfc16 a a8\stopTextSpan | }
    { \Soz d4 \Saz d16.\startTextSpan efb32 fb16 g a8\stopTextSpan | }
  }
}

sadOlsa = \relative c'' {
  \CustomSegno "" ""
  \repeat volta 2 {
    \Soz g'8.( a16) a4. |
    c8 bfk16( a) g( fb efb d c8) |
    d8( c16 bfc fb'8[ efb d]) |
    d16( c) c( bfc) d8[( c bfc)] |
    c8( bfc16 a a4.) |
    g'4( g16 fb efb d c8) |
    e16( d) d( c) c8( bfc bfc16 a) |
  }
  \alternative {
    { a4 \Saz d16.\startTextSpan efb32 fb16 g a8\stopTextSpan | }
    { \Soz a,4 \Saz a16.\startTextSpan bfc32 c16 d e8\stopTextSpan | }
  }
}

halaElemi = \relative c'' {
  \repeat volta 2 {
    \Soz d8.( e16) e4( d8) |
    d8 efb16( d) d4. |
    efb16( d c bfc c d efb fb d c) |
    c16( bfc) bfc( a) a4. |
    d16( c bfc c d8[ efb fb] |
    g8 a16 bfk a g fb efb d8) |
    a'16( g) g( fb) fb16.( g32 fb16 efb efb d) |
  }
  \alternative {
    { d4 \Saz e16.\startTextSpan d32 c16 d e8\stopTextSpan | }
    { \Soz d4 \Saz d16.\startTextSpan efb32 fb16 g a8\stopTextSpan-\MySegno #'(-0.0 . -0.0) | }
  }
}

aranagme = \relative c'' {
  \mark \markup \small "Aranağmesi"
  \repeat volta 2 {
    efb16. d32 c16 efb d8[ bfc g] |
    fb'16 efb d fb efb4 d16 c |
    d16 efb fb g a bfk a g g fb |
    fb16 efb efb d d4. |
    fb16 g a bfc c4 bfk16 a |
    a16 g g fb g fb efb d c8 |
    bfc16 c d efb g fb efb d d c |
    c16 bfc bfc a a4 r8 |
  }
}

BarlinesForm = {
  % bilmemKi
  \repeat unfold 9 { s8*5 }
  % sadOlsa
  \repeat unfold 9 { s8*5 }
  % halaElemi
  \repeat unfold 9 { s8*5 }
  % aranagme
  \repeat unfold 8 { s8*5 }
}

TheBreaks = {
  % bilmemKi
  s8*5*4 \break
  s8*5*5 \break
  % sadOlsa
  s8*5*4 \break
  s8*5*5 \break
  % halaElemi
  s8*5*4 \break
  s8*5*5 \break
  % aranagme
  \repeat unfold 2 { s8*5*4 \break }
}

MelodyForm = {
  \TurkAksagi
  \key a \karcigar
  \bilmemKi \SectionBreak
  \sadOlsa \SectionBreak
  \halaElemi \SectionBreak
  \aranagme
}

LyricsOne={
  \new Lyrics \lyricsto "MelodyForm" {
    % bilmemKi
    Bil -- mem ki sa -- fâ neş -- e bu öm -- rün __ ne -- re -- sin -- de de
    % sadOlsa
    Şâd ol -- sa gö -- nül bâ -- ri bi -- raz son __ son __ ne -- fe -- sin -- de de
    % halaElemi
    Hâ -- lâ e -- le -- mi yâ -- re ta -- ham -- mül __ he -- ve -- sin -- de de
  }
}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markuplist {
  \vspace #1
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Bilmem ki safâ neş’e bu ömrün neresinde"
      "Şâd olsa gönül bâri biraz son nefesinde"
      "Hâlâ elem-i yâre tahammül hevesinde"
      "Şâd olsa gönül bâri biraz son nefesinde"
      \vspace #1
    }
    \column {
      "Hayret bu ki eyyâm-ı mihen geçmedi gitti"
      "Lâkin bu ten-i gam-zedenin tâkati bitti"
      "Hep girye ile ömr-i azizi güzer etti"
      "Şâd olsa gönül bâri biraz son nefesinde"
      \vspace #1
    }
  }
}

usulcreate = {
  %\TurkAksagiPatternOne
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\KarcigarText \SarkiText}
  titleLC = \markup {\KarcigarTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {(Bilmem ki safâ neş’e bu ömrün neresinde)}
  composername = \markup {\MuzikText \LeonHanciyan \LeonHanciyanDATE}
  poetname = \markup {\concat {\SozText \AhmetRasim} \AhmetRasimDATE}
  usulname = \markup {\UsuluText \TurkAksagiText}
  tempopiece = \markup {""}
  musicsource = \markup {"TRT Müzik Dairesi Yayınları, TSM Repertuar No: 1698"}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 24, 2026"}
}

\paper {
  ragged-last-bottom = ##f %t is default
  %system-system-spacing.padding = #1 % default
  %system-system-spacing.basic-distance = #12 % default
  system-system-spacing.basic-distance = #14
  score-system-spacing =
  #'((basic-distance . 12)
     (minimum-distance . 6)
     (padding . 1)
     (stretchability . 12))%}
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
        \new Voice = "MelodyForm" \transpose d d <<
          \StaffOverides \MelodyForm
        >>
        \LyricsOne \LyricsTwo \LyricsThree
      >>
      %\new DrumStaff << \kudumstaff \UsulForm >>
    >>
    \layout {
      ragged-right=##f
      \context { \Score \remove "Bar_number_engraver" }
      \context {
        \Lyrics
        \override LyricText.font-size = #-0.5
        \override LyricSpace.minimum-distance = #0.9
        \override LyricHyphen.minimum-distance = #0.6
      }
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%
