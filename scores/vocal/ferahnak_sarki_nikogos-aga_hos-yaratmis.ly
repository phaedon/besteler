\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

zemin = \relative c'' {
  % Source page 1
  \slashedGrace a8 d4. d4 e8 |
  fb4 g8 a4 g8 |
  fb4 d8 fb8[ e d] |
  cb4 b8 a8 r r |
  \slashedGrace a8 d4. d4 e8 |
  fb4 g8 b8[ a g] |
  fb8[ e d] cb[ d e] |
  d4. d8 r r |
}

nakarat = \relative c'' {
  \CustomSegno "" ""
  \slashedGrace e8 d8[\p cb b] a4 b8 |
  cb4.~ cb4. |
  a8[\< b cb] d8[\> cb b] |
  % The source has a dotted quarter for the first note, an eighth too long
  a4 g8 fb4. |
  fb4\! g8 a4 b8 |
  d8[ cb b] a4 fb8 |
  a8[ g fb] eb[ fb g] |
  fb4. fb8 r r |
  \textEndMark \markup \musicglyph "scripts.ufermata"
}

meyan = \relative c'' {
  fb4.\f \slashedGrace d8 fb4. |
  e8[ fb g] fb4. |
  e4.\p e4 d8 |
  g8[ fb e] d4. |
  fb4.\f \slashedGrace d8 fb4. |
  e8[ fb g] b[ a g] |
  fb8[ e d] cb[ d e] |
  d4. d8[ cb16 d] e8 |
}

meyanTwo = \relative c'' {
  \CustomSegno "" ""
  a16[\p d] fb8[ fb] a,16[ d] fb8[ fb] |
  e8[ fb g] fb4. |
  a,16[ cb] e8[ e] a,16[ cb] e8[ e] |
  d16[ fb] e[ d] cb[ b] a4. |
  a16[\p d] fb8[ fb] a,16[ d] fb8[ fb] |
  bfb8[ a afb] g4. |
  fb8[\> e fb] a[ g fb] |
  d4. d8 r r\! |
}

nakaratTwo = \relative c'' {
  \slashedGrace e8 d8[\< cb b] a4 b8 |
  % A wavy pencil line over the bar, without "tr"
  \once \override TrillSpanner.bound-details.left.text = ##f
  cb4.~\f\startTrillSpan cb4. |
  a8[\stopTrillSpan b cb] d[ cb b] |
  % The barline is thickened in pencil, with a wavy line after it
  a4 g8 fb4. \bar "||"
  fb4 g8 a4 b8 |
  d8[ cb b] a[ g fb] |
  a8[ g fb] eb[ fb g] |
  fb4 fb8 fb r r |
}

BarlinesForm = { }

TheBreaks = {
  % The grace skips match the grace notes that start a line
  % zemin
  \grace s8 s2.*4 \break
  \grace s8 s2.*4 \break
  % nakarat
  \grace s8 s2.*4 \break
  s2.*4 \break
  % meyan
  s2.*4 \break
  s2.*4 \break
  % meyanTwo
  s2.*4 \break
  s2.*4 \break
  % nakaratTwo
  \grace s8 s2.*4 \break
  s2.*4
}

MelodyForm = {
  \YurukSemai
  \key fb \ferahnak
  \zemin \bar "||" \SectionBreak
  \nakarat \bar "||" \SectionBreak
  \meyan \bar "||" \SectionBreak
  \meyanTwo \SectionBreak
  \nakaratTwo \bar "|."
}

LyricsPrint = \markuplist {
  \vspace #1
  \fill-line {
    \column {
      "Hoş yaratmış yâri ezel"
      "Taran dil (?) gayet güzel"
      "Medhinde çok şarkı gazel"
      "Taran dil (?) gayeti güzel"
    }
  }
}

usulcreate = {
  %\YurukSemaiPattern
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\FerahnakText \SarkiText}
  titleLC = \markup {\FerahnakTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {"(Hoş yaratmış – Φαιρνάκ)"}
  composername = \NikogosAga
  composerdate = \NikogosAgaDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \YurukSemaiText}
  tempopiece = \markup {""}
  musicsource = \markup {"Kereakoglow Collection, Book II, p. 68"}
  scribe = "Konstantinos Nikolaou Kereakoglow (1888–1974)"
  collection = "Kereakoglow Collection"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 26, 2026"}
}

\paper {
  ragged-last-bottom = ##t
  %system-system-spacing.padding = #1 % default
  %system-system-spacing.basic-distance = #12 % default
  system-system-spacing.basic-distance = #14
  max-systems-per-page = 6
  markup-system-spacing.padding = #3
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
      >>
      %\new DrumStaff << \kudumstaff \UsulForm >>
    >>
    \layout {
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%
