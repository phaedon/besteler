\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

% Between \Saz and \Soz the instruments play alone, so the notes take no words.
% \Saz goes after the note that carries the last syllable.
% When a passage runs on to the next line, "(SAZ)" isn't repeated there.
Saz = {
  \melisma
  \SpanTextUp "(SAZ)"
  \once \override TextSpanner.bound-details.left-broken.text = ##f
}
Soz = \melismaEnd

yineBezmi = \relative c'' {
  % Source page 1
  \tempo 8 = 144
  d8.( cb16) b8 cb d4 d( e8 |
  d8 d16 c) d8 e16( f) e( d c bfc) c( d c8 d |
  d16 c8 bfc16) d8 d a4 g'8( f e) |
  d8.( cb16 b cb b cb) d4 \Saz e8\startTextSpan e16 d cb d |
  e4\stopTextSpan \Soz c8 d e4 e8( f g |
  e8 e16 d) d8 e16( f) e( d d c) d4( e8 |
  d4) c8 d e( f) g( f e) |
  e8( e16 d e8 e16 f) e( d c bfc c d c8 d |
  d16 c c bfc) d8-. d-. d4-. a( bfc8 |
  a4) g'8 a a4 g8( f e |
  d8 d16 c) d8 f e( d) c( bfc d) |
  c8.( bfc16 bfc a bfc a) a4 \Saz e'8.\startTextSpan d16 c d |
}

bulbulAsufte = \relative c'' {
  e4\stopTextSpan \Soz c8 d e4 e8( f g |
  f8. e16) d8 e d4 e16( fb e8 fb |
  d4) e8 fb g( fb) a( g f!) |
  f8.( e16 d8 e) e4 \Saz e16\startTextSpan f e d c d |
  e4\stopTextSpan \Soz c8 d e4 e8( fb g |
  e8 e16 d) d8 e16( f) e( d d c) d4( e8 |
  d4) c8 d e( f) g( f e) |
  e8( e16 d d8 e16 f) e( d c bfc c d c8 d |
  d16 c c bfc) d8-. d-. d4-. a( bfc16 a |
  % Source page 2
  a4) g'8 a a4 g8( f e |
  d8 d16 c) d8 f e( d) c( bfc d) |
  c8.( bfc16 bfc a bfc a) a4 \Saz fb'8.\startTextSpan e16 d e \bar "||"
}

cikipIkbal = \relative c'' {
  fb4\stopTextSpan \Soz d8 e fb4 fb( g8 |
  fb8 fb16 e) fb8 g fb16( e d8) e( fb e16 d |
  cb16 b cb8) d e fb4 fb16( g a8 g16 fb |
  c'8 bfc16 a) a8 bfc a16( g fb e fb g a8 g16 fb) |
  e8( fb) \Saz fb16\startTextSpan g fb e d e d e fb4 fb16 g |
  a4\stopTextSpan \Soz fb8 g a4 a( bfc8 |
  a8 a16 g) a8 bfc a( g16 fb) c'4( c16 bfc |
  bfc8 bfc16 a) a8 a16( g) fb( e d8) a'( g fb) |
  fb8( d e fb16 e) e( d d cb d4) \Saz e8\startTextSpan |
  f4\stopTextSpan \Soz d8 e f( e) a( g f |
  e8 e16 d) d8 e16( f) e( d d c) d4( e8 |
  d4) c8 d d4 c16( d c d e f |
  g8 f16 e) d8 e16( f) e( d c bfc c d c8 d |
  d16 c c bfc) d8-. d-. d4-. a( bfc16 a |
  a4) g'8 a a4 g8( f e |
  d8 d16 c) d8 f e( d) c( bfc d) |
  c8.( bfc16 bfc a bfc a) a4 \Saz c8\startTextSpan bfc a \bar "||"
}

gazel = \relative c'' {
  % Source page 3
  g8 fb16 g a8 g16 a bfc a bfc8 c bfc d |
  a8 a'4 g8 f g a16 bfc c8 bfc16 a |
  a4 g,16 a g8 a4~ a\stopTextSpan r8 |
  \repeat volta 2 {
    g4_\markup \column {
      \line { \bold \italic "Gazel bitene kadar…" }
      \small "*** Şiirin 3. kıt’asının ilk 3 satırı “gazel” tarzında"
      \small "serbest icra edilip esere devam edilecektir."
    } a8-. a-. g4 a8-. a-. a-. |
    g4 a8-. a-. g4 a8-. a-. a-. |
  }
}

ahMujdeler = \relative c'' {
  \Soz d4 d8 e f( e) a( g f |
  e8 e16 d) d8 e16( f) e( d d c) d( e d8 e |
  d4) c8 d e( f) g( f e) |
  e8( e16 d d8 e16 f) e( d c bfc c d c8 d |
  d16 c c bfc) d8-. d-. d4-. a( bfc16 a |
  a4) g'8 a a4 g8( f e |
  d8 d16 c) d8 f e( d) c( bfc d) |
  c8.( bfc16 bfc a bfc a) a4 \Saz c8\startTextSpan bfc a \bar "||"
}

neyUSantur = \relative c'' {
  g4 a8 bfc c dfb c bfc dfb16 c |
  c4 c16 dfb c bfc bfc a a bfc c4~ c8\stopTextSpan |
  \Soz c8.( bfc16) a8 bfc c4 c8( c dfb |
  c8 c16 bfc) c8 dfb dfb16( c c bfc) bfc8( c bfc16 a |
  a4) c8 dfb e( f) g( f e |
  e8. dfb16) c8 dfb16( e) dfb8( c bfc c dfb16 c) |
  bfc8( c4) \Saz c16\startTextSpan bfc bfc a a bfc c4 f8 |
  g4\stopTextSpan \Soz e8 f g4 g( \tuplet 3/2 { f16\=1( e f\=1) } |
  g8. f16) g8 afb16( g) g( f f e) afb4( afb16 g |
  % Source page 4
  g8 g16 f) f8 afb g( f) e( f g) |
  f8( g afb afb16 g) g( f f e f4) \Saz e8\startTextSpan |
  f4\stopTextSpan r8 \Soz f16 afb g( f e dfb) c8( dfb dfb16 c |
  c8. bfc16) c8 d? c( bfk) bfk( a c |
  c8. a16) bfk8 bfk16( a) a8( a16 g) g( a f a g f) |
  g8( a4 a16 g) g( f f e f4) \Saz e'8\startTextSpan |
}

sonMujdeler = \relative c'' {
  d4\stopTextSpan \Soz d8 e f( e) a( g f |
  e8 e16 d) d8 e16( f) e( d d c) d( e d8 e |
  d4) c8 d e( f) g( f e) |
  e8( e16 d d8 e16 f) e( d c bfc c d c8 d |
  d16 c c bfc) d8-. d-. d4-. a( bfc16 a |
  a4) g'8 a a4 g8( f e |
  d8. c16) d8 f e( d) c( bfc d) |
  c8.( bfc16 bfc a bfc a) a4~ a r8_\markup \small "(SON)"
  \textEndMark \markup \musicglyph "scripts.ufermata"
  \bar "||"
}

BarlinesForm = {
  % yineBezmi
  \repeat unfold 12 { \AksakBars }
  % bulbulAsufte
  \repeat unfold 12 { \AksakBars }
  % cikipIkbal
  \repeat unfold 17 { \AksakBars }
  % gazel
  \repeat unfold 5 { \AksakBars }
  % ahMujdeler
  \repeat unfold 8 { \AksakBars }
  % neyUSantur
  \repeat unfold 15 { \AksakBars }
  % sonMujdeler
  \repeat unfold 8 { \AksakBars }
}

TheBreaks = {
  % yineBezmi
  \repeat unfold 6 { s8*9*2 \break }
  % bulbulAsufte
  \repeat unfold 6 { s8*9*2 \break }
  % cikipIkbal
  s8*9*2 \break
  s8*9*3 \break
  \repeat unfold 6 { s8*9*2 \break }
  % gazel
  s8*9*3 \break
  s8*9*2 \break
  % ahMujdeler
  \repeat unfold 4 { s8*9*2 \break }
  % neyUSantur
  \repeat unfold 2 { s8*9*2 \break }
  s8*9*3 \break
  \repeat unfold 4 { s8*9*2 \break }
  % sonMujdeler
  \repeat unfold 4 { s8*9*2 \break }
}

MelodyForm = {
  \Aksak
  \key a \isfahan
  \yineBezmi \SectionBreak
  \bulbulAsufte \SectionBreak
  \cikipIkbal \SectionBreak
  \gazel \SectionBreak
  \ahMujdeler \SectionBreak
  \neyUSantur \SectionBreak
  \sonMujdeler
}

LyricsOne={
  \new Lyrics \lyricsto "MelodyForm" {
    % yineBezmi
    Ah __ yi -- ne bez -- mi __ çe -- me -- ne __ lâ -- le fü -- rû -- zân __ gel -- di
    müj -- de -- ler gül -- şe -- ne kim __ vak -- ti çe -- ra -- ğan __ gel -- di __
    müj -- de -- ler gül -- şe -- ne kim vak -- ti çe -- ra -- ğan __ gel -- di
    % bulbulAsufte
    bül -- bül â -- şüf -- te -- le -- nip bez -- me ga -- zel -- hân __ gel -- di
    bül -- bül â -- şüf -- te -- le -- nip __ bez -- me ga -- zel -- hân __ gel -- di __
    müj -- de -- ler gül -- şe -- ne kim vak -- ti çe -- ra -- ğan __ gel -- di
    % cikipIkbal
    çı -- kıp ik -- bâl __ i -- le gül -- zâ -- re şe -- hin şâ -- hı ci -- hân __ yâr
    il -- ti -- fat i -- le e -- der __ gül -- le -- ri __ şâ -- dü __ han -- dân
    lâ -- le -- zâ -- re __ ge -- lir __ el -- bet __ yi -- ne sul -- tâ -- nı za -- man __
    müj -- de -- ler gül -- şe -- ne kim vak -- ti çe -- ra -- ğan __ gel -- di
    % ahMujdeler
    Ah müj -- de -- ler __ gül -- şe -- ne __ kim __ vak -- ti çe -- ra -- ğan __ gel -- di __
    müj -- de -- ler gül -- şe -- ne kim vak -- ti çe -- ra -- ğan __ gel -- di
    % neyUSantur
    Ah __ ney ü san -- tur __ u re -- bâb __ ü __ def ü tan -- bur __ i -- le __ çeng __ var
    nağ -- me -- i bül -- bü -- li __ kum -- riy -- ye o -- lup __ hem __ a -- heng
    pür e -- der __ â -- le -- mi şev -- ku __ ta -- râ -- bı __ ren -- gâ -- reng
    % sonMujdeler
    müj -- de -- ler __ gül -- şe -- ne __ kim __ vak -- ti çe -- ra -- ğan __ gel -- di __
    müj -- de -- ler gül -- şe -- ne kim vak -- ti çe -- ra -- ğan __ gel -- di __
  }
}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markuplist {
  \vspace #1
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      \bold "1"
      \vspace #0.3
      "Yine bezm-i çemene lâle fürûzân geldi"
      "Müjdeler gülşene kim vakt-i çerağan geldi"
      "Bülbül âşüftelenip bezme gazelhân geldi"
      "Müjdeler gülşene kim vakt-i çerağan geldi"
      \vspace #1
    }
    \column {
      \bold "3"
      \vspace #0.3
      "Seyrolup raksı yine dilber-i mümtazların"
      "Yine eflâke çıkar nâleleri sazların"
      "Cânâ ateş bırakır şulesi âvazların"
      "Müjdeler gülşene kim vakt-i çerağan geldi"
      \vspace #1
    }
  }
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      \bold "2"
      \vspace #0.3
      "Çıkıp ikbâl ile gülzâre şehin şâh-ı cihân"
      "İltifat ile eder gülleri şâd ü handân"
      "Lâlezâre gelir elbet yine sultân-ı zaman"
      "Müjdeler gülşene kim vakt-i çerağan geldi"
      \vspace #1
    }
    \column {
      \bold "4"
      \vspace #0.3
      "Ney ü santur u rebâb ü def ü tanbur ile çeng var"
      "Nağme-i bülbül-i kumriyye olup hem aheng"
      "Pür eder âlemi şevk-u tarâbı rengâreng"
      "Müjdeler gülşene kim vakt-i çerağan geldi"
      \vspace #1
    }
  }
}

usulcreate = {
  %\aksakPattern
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\IsfahanText \SarkiText}
  titleLC = \markup {\IsfahanTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {(Yine bezm-i çemene lâle fürûzân geldi)}
  composername = \markup {\MuzikText \MunirNureddinSelcuk \MunirNureddinSelcukDATE}
  poetname = \markup {\concat {\SozText \Nedim} \NedimDATE}
  usulname = \markup {\UsuluText \AksakText}
  tempopiece = \markup {""}
  musicsource = \markup {"TRT Müzik Dairesi Yayınları, TSM Repertuar No: 17237"}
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
