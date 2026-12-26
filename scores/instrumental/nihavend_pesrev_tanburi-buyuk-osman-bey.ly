\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOff
measures={}

sectionOne = \relative c'' {
  % Source page 16, from the fourth staff
  c4 d2 \tuplet 3/2 { c8[ bfk c] } |
  bfk4. bfk8 f'[ g f efk] |
  efk8[( f efk d)] d[( efk d c)] |
  bfk4 f'8[ efk] d16[( c bfk a)] bfk4 |
  r4 d8[ efk] d[ efk d c] |
  c8[( bfk) bfk( a)] a[ g g fb] |
  % The source has no rest at the end of this bar; compare seven bars later
  g4. fb8 g[ fb] g r |
  g4. fb8 g[ fb g a] |
  bfk4. a8 g4 fb |
  bfk4. a8 bfk[ a bfk c] |
  d16[ c d efk] d8[ c] bfk[ a] g4 |
  r4 d'8[( efk)] efk[( d)] d[( c)] |
  c8[( bfk)] bfk[( a)] a[( g)] g[( fb)] |
  g4. fb8 g[ fb] g r |
  d'4 efb8[ fb] efb4 d |
  d2 cb |
  d8[ efb d efb] fb[ g fb efb] |
  d4. g8 fb4 g |
  r4 fb8[ g] a bfk4 a16[( g)] |
  g4. fb16[( efb)] efb4. d16[( cb)] |
  d4 r8 fb g4 r |
  g4~ g16[ a( g fb)] fb4~ fb16[ g( fb efb)] |
  efb4~ efb16[ fb( efb d)] d8[ c] bfk4 |
  r4 c8[ bfk] c4 \tuplet 3/2 { f8[ e f] } |
  efk8 d4 c8 bfk4 a |
  r4 a8[ bfk] c4 d8[ c] |
  c8[ bfk a g] bfk[ a g fb] |
}

sectionOneFirstEnding = \relative c'' {
  g4. b8 c4 r |
}

sectionOneSecondEnding = \relative c'' {
  g4. a8 bfk4 r |
}

sectionTwo = \relative c'' {
  bfk2 f! |
  \tuplet 3/2 { g8[ f g] } \tuplet 3/2 { a[ g a] } bfk2 |
  r4 a8[ bfk] a4 g |
  fb2 d |
  r4 a'8[ bfk] a4 g |
  a8[ bfk16( c)] bfk8[ a] a[ g16( a)] g8[ fb] |
  g2~ g4 r |
  a16[( g a bfk)] a8[ g] fb2 |
  r4 a8[ g] fb[ efb] d4 |
  r4 d8[ efb] fb4 g |
  a4. bfk8 c4 d |
  c4 d8[ efk] efk[ efk d c] |
  c8[ bfk bfk a] a[ g g fb] |
  g4. b8 c4 r |
  c8 d4 c8 bfk[ a] g[ a] |
  c8 d4 c8 bfk[ a] g r |
  d'8 efk4 d8 d[ c bfk c] |
  d8[ efk d c] c4 bfk |
  r4 a'8[ bfk!] a4 g |
  fb4 efb8[ d] efb[ d] cb4 |
}

sectionTwoFirstEnding = \relative c'' {
  d4. fb8 g4 r |
}

sectionTwoSecondEnding = \relative c'' {
  g4. a8 bfk4 r |
}

sectionTwoThirdEnding = \relative c'' {
  g4. fb'8 g4 r-\MyRehearse #'(0 . -1) "D.C." |
}

BarlinesForm = { }

TheBreaks = {
  % sectionOne: 27 bars and two endings, in groups of seven
  \repeat unfold 3 { s1*4 \break s1*3 \break }
  s1*4 \break
  s1*4 \pageBreak
  % sectionTwo: 20 bars and three endings
  \repeat unfold 2 { s1*4 \break s1*3 \break }
  s1*4 \break
}

MelodyForm = {
  \Sofyan
  \defaultTimeSignature
  \tupletUp
  \key g \nihavend
  \repeat volta 2 { \sectionOne }
  \alternative {
    { \sectionOneFirstEnding }
    { \sectionOneSecondEnding }
  }
  \SectionBreak
  % The source has no repeat sign after the second ending
  \bar ".|:-||"
  \sectionTwo
  \MyVolta \markup {\volta-number "1."}
  \sectionTwoFirstEnding \bar ":|."
  \MyVoltaNext \markup {\volta-number "2."}
  \sectionTwoSecondEnding \bar "||"
  \MyVoltaNext \markup {\volta-number "3."}
  \sectionTwoThirdEnding \MyVoltaOff \bar "||"
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = { }

MelodyFormMidi = { }

UsulFormMidi = { }

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\NihavendText \PesrevText}
  titleLC = \markup {\NihavendTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {"(Πιστρέφ. Νεαβέν.)"}
  composername = \TanburiOsmanBey
  composerdate = \TanburiOsmanBeyDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  % The source doesn't name the usul
  usulname = \markup {\UsuluText \DevriKebirText}
  tempopiece = \markup {""}
  musicsource = \markup {"Kereakoglow Collection, Book I, p. 16"}
  scribe = "Konstantinos Nikolaou Kereakoglow (1888–1974)"
  collection = "Kereakoglow Collection"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 26, 2026"}
}

\paper {
  ragged-last-bottom = ##t %t is default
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
    >>
    \layout {
    }
  }
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%
