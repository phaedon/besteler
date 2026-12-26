\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

MelodyOne = \relative c' {
  c'4( d2 e8 f e d c bfc) r8 e( d) e d4.( bfc8 c bfc c d16 e) d8( c bfc a a4) r
  d4( c8 bfc a4 d) c8( d16 e d8 c bfc8. a16 g4) a8( c bfc a a16 g g fb g8 a
  g4) a8( bfc c bfc c) d16( e) d8( c4 bfc8 a bfc a g8 a8. g16 fb8 g a bfc c d c4) bfc8( c bfc8. a16 g8 a) r8 a4( bfc8 c4 d |
  d8 e16 f e8 d c8 bfc e8 d16 c c2) r8 e8( d) e d8.( c16 bfc8 c bfc c d16 e d c c8) c4( bfc8 d16 c c bfc c4)
  e4( f8. e16 d4 a'8. g16 g8 f e d e d c bfc) d( f e d c bfc a g~
  g4) a8( bfc c bfc c) d16( e) d8( c4 bfc8 a bfc c16 d c bfc bfc8 a bfc c bfc c bfc a a4) bfc8 c d4. f8 e8( d4) f8 e8.( d16) c4 |
  g'8.( f16 f8. e16 e8 d4 efb8 g16 fb efb d c8 bfc) r8 e( d) e d8.( c16 c8. bfc16 bfc8. a16 a4) a8( c4 bfc16 a a4) r
  e'4( f8. e16 d4 a'8. g16 g8 f e d d16 f e d c8 bfc) d( f e d c bfc a g~
  g4) a8( bfc c bfc c) d16( e) d8( c4 bfc8 a bfc a g a8. g16 fb8 g a bfc c d c4) bfc8( c bfc8. a16 g8 a a8 c4 bfc16 a a2) |
}

MelodyTwo = \relative c' {
  bfc'4( c bfc8 c dfb dfb16 c c2) r8 c4 dfb8 c8.( b16 a4 b8 c b a) gb4( a~ a) r
  b8.( d16 c8 b a4 e' d8 f e d d16 c c b c4) b16( c d4 c16 b b8. a16 g4~
  g) g8( a g a g) c b4( c~ c2) r4 c8( d c8. b16 a4~ a) a8( b a4 g8 fb g fb g fb g fb g a16 b |
  a8 g fb e e4. a8 gb4 a) r8 e'8( d) e d8.( c16 b8 c b c d16 e d c) r8 c4( b8 d16 c c b c4)
  r4 d~( d e~ e2~ e8 f e d d8 e4 d8 d16 c c b c4)
  r4 d( d) e r8 e4.( e8 f e d d8 e4 d8 d16 c c b c4) r4 c8 c c4. c16( b) c4. c16( b) c4 e8.( d16) |
  d8.( c16 c8. bfc?16 bfc8. a16 a8 bfb d16 cb bfb a g8 fb) r8 a4 bfb8 a( bfb a bfb cb d16 e cb8 bfb a) cb4( bfb16 a a2)
  d4.( cb8 bfb a e'4) r8 d16( e d8 cb bfb4 a a16 bfb cb4 bfb16 a a g g fb g8 a
  g4) g8( a g a g) a r8 g4( a8 bfc c bfc c) r8 bfc4( c8 bfc8. a16 g8 d' c4) bfc8( c bfc8. a16 g8 a a8 c4 bfc16 a a4) r-\MyRehearse #'(-2.0 . -2.0) "(Fine)" |
}

Aranagme = \relative c' {
  \repeat volta 2 {
    \SpanTextUp "Aranağme" g''8.\startTextSpan c16 b c a b g a f g e f d8 |
    e8 f16 g a8 g16 f e f e d c d c bfc |
  }
  \alternative {
    {
      a16 bfc c d e f e d c8 c16 bfc c a bfc g |
      a8. bfc16 c8 d e fb g a |
    }
    {
      a,16 bfc c d e f e d c8 [c16 bfc] c a bfc g |
      a2. r4\stopTextSpan |
    }
  }
}

BarlinesForm = {
  \repeat unfold 6 { \dottedBars 2 4,4,6,6,4 }
  % The aranağme is outside the usul, in short bars.
  \omit Staff.TimeSignature
  \time 4/4 \quarterBeams
}

TheBreaks = {
  \autoLineBreaksOff
  \repeat unfold 6 { s2*8 \break s2*6 \break s2*10 \break }
  \repeat unfold 3 { s1*2 \break }
}

MelodyForm = {
  \AgirCenber
  \key a \ussak
  \MelodyOne \bar "||"
  \MelodyTwo \bar ".|:-|."
  \Aranagme \bar "|."
}

LyricsOne = {
  \new Lyrics \lyricsto "MelodyForm" {
    Ah câ -- mı lâ -- lin su su sun sun pe -- yâ pey pey
    hâ -- tı -- rı mes -- tâ -- tâ -- tâ -- ne yap
    a -- man a -- man a -- man a -- man of
    hâ -- tı -- rı mes -- tâ -- tâ -- tâ -- ne yap vay
    % Meyân
    Ah ey -- le -- sün vas -- lın -- lın -- lın
    ha -- râ -- râ -- bât il -- le -- rin ma -- mu -- mu -- rı  şevk
    a -- man a -- man a -- man a -- man of
    il -- le -- rin ma -- mu -- mu -- mu -- rı şev şevk vay
  }
}

LyricsPrint = \markup {
  \fill-line {
    \column {
      \null
      "Câm-ı lâ'lin sun pey-â pey hâtır-ı mestâne yap"
      "Bir kadehle sâkıyâ gel ben yıyık virane yap"
      "Eylesün vaslın harâbât illerin ma'mur-ı şevk"
      "Gel kenar-ı siyne-i uşşâka işretHane yap"
      "Aman aman aman aman of bâtır-ı mestane yap"
    }
  }
}

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\UssakText \BesteText}
  titleLC = \markup {\UssakTextLC \BesteTextLC}
  formUC = \BesteText
  formLC = \BesteTextLC
  subtitleText = \markup {(Câm-ı lâ'lin sun pey-â pey hâtır-ı mestâne yap)}
  composername = \ZaharyaEfendi
  composerdate = \ZaharyaEfendiDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AgirCenberText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  scribe = "Adam Good"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"June 29, 2010"}
}

\paper {
  ragged-last-bottom = ##t %t is default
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
        \LyricsOne
      >>
    >>
    \layout {
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/32) }
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%
