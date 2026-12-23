\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

% Between \Saz and \Soz the instruments play alone or a syllable is held, so the
% notes take no words. \Saz goes after the note that carries the last syllable.
Saz = \melisma
Soz = \melismaEnd

% A circled section letter, with a remark after it
Harf = #(define-event-function (letter remark) (string? string?)
          #{ ^\markup { \circle \bold \small #letter \italic \small #remark } #})
Sazlar = _\markup \italic \small "(sazlar)"

% The small dashed notes of the Kasab havası, which are optional
UfakFa = { \Saz \teeny fb16] \normalsize \Soz }

% The last three eighths of a bar beamed together, as in the source
AksakUc = { \Aksak \set Timing.beatStructure = 2,2,2,3 }
DevriTuranUc = { \DevriTuran \set Timing.beatStructure = 2,2,3 }

tavladaBesler = \relative c'' {
  % Source page 1
  \tempo 4 = 76
  \autoBeamOff
  \Saz d2 g,16[( a bfc c] d[ e! f! g)] \bar "||"
  f16[( e f8)] \Soz f-\Harf "B" "(bir kişi) (Destan, Adana)" f f f f4 |
  g16[ \Saz f!( e g] f32[ g] f8 e16) \Soz g8.[( f!16] efk[ d efk8-.)] |
  g8 g g2 bfk16[( \Saz a g fb] | efb4. d16[ c] c2) |
  \Soz efb16[( d c bfc] c8) r fb-\Harf "C" "" g a a |
  a4 c16[( bfk a g] fb8 efb4 d8) |
  d8 g \slashedGrace g8 fb8[( efb)] \slashedGrace fb8 efb8( d4.) \bar "||"
}

aranagmeA = \relative c'' {
  \tempo 4 = 84
  \autoBeamOn
  \Soz d4.(-\Harf "A′" "(aranağme)" \Sazlar \Saz g8) fb( efb) d( c) |
  bfc( c) d( efb) fb( d) efb( c) |
  d8.( efb16) fb8( g) fb( efb) d( c) |
  g'8.( fb16) efb8( g) fb( d) efb( c) |
  d4.( g8) fb( d) efb( c) |
  bfc8.( c16) d8( efb) fb( d) efb( c) |
  d8.( efb16) fb8( fb) fb( efb) d( c) |
  g'8.( fb16) efb8( g) fb( d) efb( c) |
  d2 g,16( a bfc c d e! f! g) \bar "||"
}

adanaIcinde = \relative c'' {
  \autoBeamOff
  f16[( e f8-.)] \Soz f-\Harf "B" "(bir kişi)" f f f f4 |
  g16[( \Saz f! e g] f32[ g] f8 e16) \Soz g8.[( fb16] efb[ d efb8-.)] |
  g8 g g2 bfk16[( \Saz a g fb] | efb4. d16[ c] c2) |
  \Soz efb16[( d c bfc] c8) r d-\Harf "C′" "" efb efb efb |
  efb8 efb d16[( efb fb efb] d8 efb4 d8) |
  d8 g fb[( efb)] \slashedGrace fb8 efb8( d4.) |
}

aranagmeD = \relative c'' {
  \tempo 8 = 192
  \autoBeamOn
  \Soz
  << { \voiceOne d8 d\rest } \new Voice { \voiceTwo d4 } >> \oneVoice
  \Saz d8-\Harf "D" "(aranağme)" \Sazlar d d r d-. d-. d-. |
  d8 r d d d r g-. g-. g-. |
  fb4 g a a8-. a-. a-. |
  a4-. bfk8 a g4-. a8-. b!-. c-. |
  bfk8( a) a( g) g( fb) g4( d8) |
  efk8( fb) g( fb) g4 a( bfc8) |
  c4 d c bfk( a8) |
  bfk8[( a g fb] efb) r fb-. g-. a-. |
  g8( fb) fb( efb) efb( d) d4. |
  g4 fb g a8-. a-. a-. |
  a4-. bfk8( a g4-.) a8( b! c) |
  bfk8[( a g fb] efb) r fb-. g-. a-. |
  g8( fb) fb( efb) efb( d) d4. |
  d4-. efb8( d) c( bfc) c4( bfc8) |
  c4-. efb8( d) c( d) efb4( d8) |
  efb4-. fb8( g) a4-. bfk8( a g) |
  fb8( efb) fb( g) a( fb) g4( fb8) |
  % Source page 2
  g4-. efb8( d) c( bfc) c4( bfc8) |
  c8 r efb( d) c( d) efb4( d8) |
  efb8 r fb( g) a4-. bfk8( a g) |
  g8( fb) fb( efb) efb( d) d4( c8) \bar "||"
  d4-. fb8( g) a4-. bfk8( a g) |
  fb8( efb) fb( g) a4-. bfk8( a g) |
  fb8( efb) fb( g) a4-. bfk8( a g) |
  g8( fb) fb( efb) efb( d) d4( c8) \bar "||"
}

beyogluBir = \relative c'' {
  \autoBeamOff
  d4. r8 g,16[( a bfc c] d[ e! f! g)] \bar "||"
  f16[( e f8-.)] \Soz f-\Harf "E" "" f a16[( g f e] d4) |
  d8 e4( d8) \slashedGrace e8 d8( c4 bfc8) |
  bfc16[( f'!)] e[( d)] d8[( c16 bfc)] \slashedGrace c8 bfc8( a4.) \bar "||"
}

aranagmeF = \relative c'' {
  \tempo 4 = 80
  \autoBeamOn
  \repeat volta 2 {
    \Soz a4-\Harf "F" "(aranağme)" \Sazlar \Saz bfc bfc8( g) a( bfc) |
    c8[( d16 e d8 c]) bfc8.( a16 g4) |
    r16 a( bfc c) d( efb fb a) \slashedGrace a8 g8.( fb16) fb( efb efb d) |
  }
  \alternative {
    { d8( g4 f16 e!) d16( e d c) bfc( a g8-.) | }
    { d'4.( g8) fb( efb) d( c) \bar "||" }
  }
  \repeat unfold 2 { efb16 d( efb c) } \repeat unfold 2 { efb16 d( efb c) } |
  d8( \slashedGrace fb8 efb16 d) c( bfc c8-.) g16( a bfc c d efb fb g) |
  a16( g) g( fb) fb( efb) efb( d) d8( c'4 bfk16 a) |
  g16( a g fb) efb( d c8-.) efb16( d efb c) efb( d efb c) |
  efb16( d efb c) efb( d efb c) d8( efb16 d) c( bfc c8-.) |
  g16( a bfc c) d( efb fb g) a( g) g( fb) fb( efb) efb( d) \bar "||"
  d4. r8 g,16( a bfc c d e! f! g) \bar "||"
}

yalcinKayalar = \relative c'' {
  \autoBeamOff
  f16[( e f8-.)] \Soz f-\Harf "B" "(bir kişi)" f f f f4 |
  g16[( \Saz f! e g] f32[ g] f8[ e16)] \Soz g8.[( f16] efb[ d efb8-.)] |
  g8 g g2 bfk16[( \Saz a g fb] | efb4. d16[ c] c2) |
  \Soz efb16[( d c bfc] c8) r fb-\Harf "C″" "" g g g |
  g4 g16[( fb g a] fb4. efb8) |
  d8 g fb[( efb)] \slashedGrace fb8 efb8( d4.) \bar "||"
}

aranagmeG = \relative c'' {
  \tempo 8 = 192
  \autoBeamOn
  \Soz d4-.-\Harf "G" "(aranağme)" \Sazlar \Saz d-. d8 d d |
  d4-. d-. d8 d d \bar ".|:-|"
  c4-. bfc8( c) d4( c8) |
  d8[( efb d efb)] fb4( efb8) |
  d4-. a'8( g) fb4( e8) |
  d4-. a'8( g) g4( g8) |
  c,4-. bfc8( c) d4( c8) |
  d8[( efb d efb)] fb4( efb8) |
  d4-. a'8( g) fb4( efb8) |
  d4-. d8( a') d,4( d8) \bar ":..:"
  % Source page 3
  d4-. a'8( g) fb4( e8) |
  d8[( efb d efb)] fb4( efb8) |
  d4-. a'8( g) fb4( e8) |
  d4-. d8( c) d4 d8 \bar ":..:"
  d4-. fb8( efb) d4( c8) |
  d4-. fb8( efb) d4( c8) |
  d4-. fb8( efb) d4( c8) |
  bfc8( a) bfc( c) d4 d8 \bar ":..:"
  bfc8[( c) d( efb)] fb4( efb8) |
  d8[( efb) d( efb)] fb4( efb8) |
  \slashedGrace e8 d8( c) d( e) fb4( e8) |
  d4-. d8 d d4 d8 \bar ":..:"
  d'4-. d-. d8-.( d-. d-.) |
  d4-. d-. d8-.( d-. d-.) |
  d4-. c8-.( bfc-.) a-. bfc-. c-. |
  a4-. a-. d8-. d-. d-. |
  d4-. c8( bfc) a-.( bfc-. c-.) |
  a4-. a-. a8-. a-. a-. |
  d4-. c8( bfc) a-.( bfc-. c-.) |
  a4-. a-. d8-.( d-. d-.) |
  d4-. c8( bfc) a-.( bfc-. c-.) |
  a4-. a-. a( g8) \bar ".|:-|"
  fb8( g) a( bfc) c4( a8) |
  bfk8( a) g( a) fb4( efb8) |
  fb8( g) a( bfk) a4( g8) |
  fb8( efb) efb( d) d4( d8) \bar ":..:"
  d4-. c8( bfc) a-.( bfc-. c-.) |
  a4-. a-. d8-.( d-. d-.) |
  d4-. c8( bfc) a-.( bfc-. c-.) \bar "||"
  a4-. a-. a( a8) \bar ":..:"
  a4-. a-. a( a8) |
  fb8( g) a( bfk) c4( a8) |
  bfk8( a) g( a) fb4( efb8) |
  fb8( g) a( bfk) a4( g8) |
  fb8[( efb) efb( d)] d4( d8) \bar ":..:"
  bfc'8( c) d( efb) fb4( efb8) |
  d8( efb) d( efb) fb4( efb8) |
  \slashedGrace e8 d8( c) d( efb) fb4( efb8) |
  d4-. d8( c) d4( d8) \bar ":|."
}

isteGeldi = \relative c'' {
  \autoBeamOff
  d4. r8 g,16[( a bfc c] d[ e! f! g)] |
  f16[( e f8-.)] \Soz f-\Harf "B" "(bir kişi)" f f f f4 |
  g16[( \Saz f! e g] f32[ g] f8 e16) \Soz g8.[( fb16)] efb[( d efb8-.)] |
  g8 g4.( g4) bfk16[( \Saz a g fb] | efb4. d16[ c] c2) |
  \Soz efb16[( d c bfc] c8) r d-\Harf "C" "" efb efb efb |
  efb8 efb d16[( efb fb efb] d8 efb4 d8) |
  d8 g fb[( efb)] \slashedGrace fb8 efb8( d4.) |
}

kasabHavasi = \relative c'' {
  d2-\Harf "A" "(Kasab havası)" c4 d |
  d4.( c8) g'8.[ \UfakFa a8.[ \UfakFa |
  g4( \Saz \teeny fb8[ \normalsize efc)] \Soz f!4 efc8[( d)] |
  c4 d d4.( c8) |
  g'8.[ \UfakFa a8.[ \UfakFa g4( \Saz \teeny fb8[ \normalsize efc)] \Soz |
  fb4 efc8[( d)] c4-\Harf "B" "" d8[( efc)] |
  f2( \Saz f8 efc4. | efb4. d16[ c] c2) |
  \autoBeamOn
  \Soz efb16(-\Harf "C" "(aranağme)" \Sazlar \Saz d c8-.)
  % Source page 4
  efb16( d c8-.) c4-. g-. |
  efb'16( d c8-.) efb16( d c8-.) c4-. g'-. |
  efb16( d c8-.) efb16( d c8-.) c4-. g-. |
  bfc8[( c) d( efb)] fb4 efb16( d c8-.) |
  \autoBeamOff
  d2( d8[ c)] \Soz bfc-\Harf "B′" "" c |
  d8 d4. d8 g[( fb efb)] |
  \slashedGrace fb8 efb8 d4. d r8 \bar ".|:-|"
  \autoBeamOn
  \Saz fb8(-\Harf "D" "(aranağme)" \Sazlar g16 a) fb8.( efb16) d( efb d efb) fb8.( efb16) |
  fb8( g16 a) g( fb efb8) efb16( d c8-.) d4-. \bar ":..:"
  \autoBeamOff
  d2 \Soz c4-\Harf "A" "" d |
  d4.( c8) g'8.[ \UfakFa a8.[ \UfakFa |
  g4( \Saz \teeny fb8[ \normalsize efc)] \Soz f!4 efc8[( d)] |
  c4 d d4.( c8) |
  g'8.[ \UfakFa a8.[ \UfakFa g4( \Saz \teeny fb8[ \normalsize efc)] \Soz |
  f!4 e8[( d)] c4-\Harf "B" "" d8[( e)] |
  f2( \Saz f8 efc4. | efb4. d16[ c] c4.) r8 |
  \autoBeamOn
  \Soz g'4-\Harf "C′" "(aranağme)" \Sazlar \Saz fb8( efb) fb( g) efb16( d c8-.) |
  g'4 fb8( efb) fb( g) efb16( d c8-.) |
  g'4 fb8( efb) fb4 g |
  g4 fb8( efb) fb( g) efb16( d c8-.) |
  bfc8[( c) d( efb)] fb4 efb16( d c8-.) |
  \autoBeamOff
  d2( d8[ c)] \Soz bfc-\Harf "B′" "" c |
  d8 d4. d8-. g[( fb efb)] |
  \slashedGrace fb8
  \set melismaBusyProperties = #'(melismaBusy)
  efb8( d4.)
  \unset melismaBusyProperties
  d4. r8 \bar ".|:-|"
}

aranagmeH = \relative c'' {
  \autoBeamOn
  \Saz d8-.(-\Harf "H" "(aranağme)" \Sazlar c16 bfc) bfc( a g8-.) bfc16( c d c) d8-.( g-.) |
  d8-.( c16 bfc) bfc( a g8-.) bfc16( c d c) d4 \bar ":..:"
  d8.( c16) d8( g) g8.( f!16) f8( efc) |
  d8.[( c16) d8( g)] g8.( f!16) f8( efc) \bar "||"
  f!4 efc16( d c d) efc4.( d8) \bar ":..:"
  f!4 efc16( d c8-.) d4. r8 \bar "||"
  d8.( c16) d8( g) f!4 efc16( d c8-.) |
  d8.[( c16) d8( g)] f!4 efc16( d c8-.) |
  d4. r8 g,16( a bfc c d e! f! g) \bar "||"
}

beyogluIki = \relative c'' {
  \autoBeamOff
  f16[( e f8-.)] \Soz f-\Harf "E" "(bir kişi)" f a16[( g f e] d4) |
  d8 e4( d8) \slashedGrace e8 d8( c4 bfc8) |
  bfc16[( f'!)] e[( d)] d8[( c16 bfc)] \slashedGrace c8 bfc8( a4.) |
}

aranagmeI = \relative c'' {
  \tempo 4 = 84
  \autoBeamOn
  \Soz a4.(-\Harf "I" "(aranağme)" \Sazlar \Saz g8) a[( g) c( bfc)] |
  a4.( g8) a4 e' |
  d8[( e16 f! e8 d)] e( c) d( bfc) |
  c8( g) a( bfc) c( bfc) c r |
  g'4.( fb8) g( fb) g( a) |
  bfk16( a g8) f!( e) d( c) \slashedGrace g'8 f( e) |
  d8( c4 bfc8) c( a) bfc( g) |
  a4. a8 a r a r |
  % Source page 5
  a4.(-\Harf "I" "" g8) c( bfc16 c) d8( c16 bfc) |
  c16( bfc a4 g8) a4 e' |
  d8[( e16 f! e8 d)] e( c) d( bfc) |
  c8( g) a( bfc) c( bfc) c r |
  g'4.( fb8) g( fb) g( a) |
  bfk16( a g8) f!( e) d( c) a'16( g f e) |
  d8( c4 bfc8) c( a) bfc( g) |
  a4. a8 a r a r \bar "||"
  g'4.(-\Harf "J" "" fb8) g( fb) g( a) |
  bfk16( a g8) fb( efb) d( c) g'4 |
  a16( g fb8-.) g16( fb efb8-.) fb16( efb d8-.) efb16( d c8-.) |
  fb8[( g16 a g8 fb)] efb[( d) c( bfc)] |
  a16( g a8-.) bfc16( a bfc8-.) c16( bfc c8-.) d( e!) |
  d8( c4 bfc8) a( g) a'16( g f! e) |
  d8( c4 bfc8) c( a) bfc( g) \bar "||"
  a4.( a8) a r a r \bar ":..:"
}

aranagmeK = \relative c'' {
  \tempo \markup \concat {
    \small \rhythm { 4.~ 4 } \override #'(font-series . normal) " = 40"
  }
  a4.-\Harf "K" "(aranağme)" a4 a a4. \bar "||"
  a4-. c8( c4-.) bfc a( a8) |
  a4 c8( c4-.) bfc a( a8) |
  a4 e'8( e4-.) d c( bfc8) |
  c4 c8( c4-.) c c( c8) |
  g4 c8( c4-.) bfc a( bfc8) |
  g4 c8( c4-.) bfc e( e8) |
  d4 c8( bfc4-.) bfc d( d8) |
  a4 a8( a4) a a( a8) \bar ":..:"
  a4(-\Harf "L" "" g8) a( bfc) c4 d( e8) |
  a,4( g8) a( bfc) c4 d( efb8) |
  efk4 d8( c4-.) fb efk8( d4-.) |
  a'4 g8( fb4-.) efb( d8) c4-. |
  a4( g8) a( bfc) c4 d( e8) |
  d4 c( bfc8) bfc4 d( d8) |
  a4 a8( a4-.) a a( a8) \bar "||"
}

cifteTabanca = \relative c'' {
  \tempo 4 = 76
  \autoBeamOff
  a2 g16[( a bfc c] d[ e f! g)] |
  f16[( e f8-.)] \Soz f-\Harf "B" "" f f f f4 |
  g16[( \Saz f! e g] f32[ g] f8[ e16)] \Soz g8.[( fb16] efb[ d efb8)] |
  g8 g g2 bfk16[( \Saz a g fb] | efb4. d16[ c] c2) |
  \Soz efb16[( d c bfc] c8) r d-\Harf "C" "" efb efb efb |
  efb4 d16[( efb fb efb] d8 efb4 d8) |
  d8 \slashedGrace a'8 g fb[( efb)] \slashedGrace fb8 efb8( d4.) \bar "||"
}

cirpanHavasi = \relative c'' {
  \autoBeamOn
  \Soz d4.(-\Harf "M" "Aksak (Çırpan havası)" \Sazlar \Saz d8) d4 d( d8) \bar "||"
  bfc8( c) d( efc) c4-. g'8( f! efc) |
  efc8( d) d( c) c( bfc) bfc( a g) |
  bfc8( c) d( efc) c4-. g'8( f! efc) |
  d4.( c8) bfc( c) d4. \bar ":|."
  % Source page 6
  f!4.(-\Harf "M′" "" gfc8) f( efc) d4( efc8) |
  f!16( efc d8) efc( f) efc( d) c4. |
  bfc8( c) d( efc) c4-. g'8( f! efc) |
  efc8( d) d( c) c( bfc) bfc( a g) |
  bfc8( c) d( efc) c4-. g'8( f! efc) |
  efc8( d) d( c) bfc( c) d4. |
  c8(-\Harf "M″" "" bfc) c( d) c( bfc) a( g a) |
  \slashedGrace c8 bfc8( a) bfc( c) bfc( a) g( a bfc) |
  c8( bfc) c( d) c( bfc) bfc( g a) |
  bfc8.[( a16 bfc8 c)] bfc( a) g4. |
  bfc8( c) d( efc) c4-. g'8( f! efc) |
  d4.( c8) bfc( c) d4( c8) \bar "||"
}

nazliYarden = \relative c'' {
  \tempo 4 = 76
  \autoBeamOff
  d4. r8 g,16[( a bfc c] d[ e f! g)] |
  f16[( e f8-.)] \Soz f-\Harf "B" "" f f f f4 |
  g16[( \Saz f! e g] f32[ g] f8 e16) \Soz g8.[( fb16] efb[ d efb8-.)] |
  g8 g g2 bfk16[( \Saz a g fb] | efb4. d16[ c] c2) |
  \Soz efb16[( d c bfc] c8) r d-\Harf "C" "" efb efb efb |
  efb4 d16[( efb fb efb] d8 efb4 d8) |
  d8 g \slashedGrace g8 fb[( efb)] efb8( d4.) \bar "||"
}

tekfurdagiHavasi = \relative c'' {
  \tempo 8 = 192
  \autoBeamOn
  \Soz d4-\Harf "A" "(Tekfurdağı havası)" \Sazlar \Saz d fb8( g) a4. \bar "||"
  a4 a g8( fb) a( g fb) |
  e!4.( d8) fb( g) a4 bfc8 |
  c16( bfc c d) bfc8( a) g( fb) a( g fb) |
  e4.( d8) e( fb) g( a bfk) |
  a8[( g f! e)] d( c) bfc( c d) \bar ":..:"
  a4 a fb'8( g) a4 a8 \bar "||"
  a,4-\Harf "B" "" a g d'8( c e) \bar "||"
  \slashedGrace e8 d8( c4 bfc8) a( g) e'( fb g) |
  a8( g) f!( e) d( c) bfc( c d) |
  a4 a d8( e) f!4( f8) |
  f!4-. f8( f) f( e) e( db e) |
  g8( fb) efb( d) c4-. d8( efb fb) |
  g16( fb g a) fb8( efb) d( c) bfc( c d) |
  a4 a d8( e!) f!4( f8) |
  f!4-. f8( f) f( e) e( db e) |
  g8( fb) efb16( d c bfc) c4-. d8( efb fb) |
  g16( fb g a)
  % Source page 7
  fb8( efb) d( c) bfc( c d) \bar ".|:-|"
  a4-\Harf "B′" "" a g \slashedGrace e'!8 d8( c e) |
  \slashedGrace e8 d8( c4 bfc8) a( g) d'( c e) |
  d8( c4 bfc8) a( g) e'( fb g) |
  a8( g) f!( e) d( c) bfc( c d) \bar ":|."
}

kinaHavasi = \relative c'' {
  a4-\Harf "A" "(Kına havası)" _\markup \italic \small "(aksak)" a bfc8( c) d4( efc8) |
  f!16( efc f g) f8( efc) d( c) g'( f a) |
  g4 g bfc,8( c) d4( efc8) |
  fb16[( efc f! g] f8 efc) d( c) g'( f a) |
  g4 g bfc,8( c) d4( efc8) |
  f!16( efc f g) f8( efc) d( c) f( efc g) \bar "||"
  d4-\Harf "B" "" d d g8( f! a) |
  g8 f!4 efc8 d( c) c'( bfk a) |
  g8 f!4 efc8 d( efc) f( efc g) \bar ":..:"
  d4-\Harf "C" "" d d8( efc) f!( efc d) |
  c8( bfc) a( g) bfc( c) d( efc f!) |
  d4 d d8( efc) f!( efc d) |
  c8( bfc) a( g) bfc( c) d( efc f!) |
}

beyogluSon = \relative c'' {
  \autoBeamOff
  d2 g,16[( a bfc c] d[ e! f! g)] |
  f16[( e f8-.)] \Soz f-\Harf "E" "" f a16[( g f e] d4) |
  d8 e4( d8) e16[( d] c4) \Saz bfc8 |
  \Soz bfc16[( fb')] e[( d)] d8[( c16 bfc)] \slashedGrace c8 bfc8( a4.) |
  a2(^\markup \italic "son" a4) r \bar "|."
}

BarlinesForm = { }

TheBreaks = { }

MelodyForm = {
  \Sofyan
  \key a \gerdaniye
  \tavladaBesler \SectionBreak
  \aranagmeA \SectionBreak
  \adanaIcinde \SectionBreak
  \AksakUc
  \aranagmeD \SectionBreak
  \Sofyan
  \beyogluBir \SectionBreak
  \aranagmeF \SectionBreak
  \yalcinKayalar \SectionBreak
  \DevriTuranUc
  \aranagmeG \SectionBreak
  \Sofyan
  \isteGeldi \SectionBreak
  \kasabHavasi \SectionBreak
  \aranagmeH \SectionBreak
  \beyogluIki \SectionBreak
  \aranagmeI \SectionBreak
  \Curcuna
  \aranagmeK \SectionBreak
  \Sofyan
  \cifteTabanca \SectionBreak
  \AksakUc
  \cirpanHavasi \SectionBreak
  \Sofyan
  \nazliYarden \SectionBreak
  \AksakUc
  \tekfurdagiHavasi \SectionBreak
  \kinaHavasi \SectionBreak
  \Sofyan
  \beyogluSon
}

LyricsOne={
  \new Lyrics \lyricsto "MelodyForm" {
    % tavladaBesler
    Tav -- la -- da bes -- ler -- ler __ bir __ sa -- çı du -- ru __ ah __
    al -- nı -- ma ya -- zıl -- mış __ mev -- lâ -- nın __ yo -- lu
    % adanaIcinde
    A -- da -- na i -- çin -- de __ Şah __ Mu -- rad su -- yu __ ah __
    su -- lar da ar -- zu i -- der __ Bey -- oğ -- lu __ de -- yu
    % beyogluBir
    Bey -- oğ -- lu __ Bey -- oğ -- lu __ Ser -- ars -- lan su -- yu
    % yalcinKayalar
    A -- da -- na i -- çin -- de __ yal -- çın ka -- ya -- lar __ ah __
    ev -- vel at -- lı gi -- der __ son -- ra ya -- ya -- lar
    % isteGeldi
    İş -- te gel -- di bey -- ler __ i -- le __ a -- ğa -- lar __ ah __
    an -- lar da ar -- zu i -- der __ Bey -- oğ -- lu __ de -- yu
    % kasabHavasi
    Tu -- na -- da __ çır -- par be -- zi -- ni __
    Tu -- na -- da __ çır -- par be -- zi -- ni __ kim sev -- mez __ ""
    hay -- di mo -- ri Bul -- gar __ kı -- zı -- nı
    ö -- pey -- dim __ e -- lâ gö -- zü -- nü
    ö -- pey -- dim __ e -- lâ gö -- zü -- nü kim sev -- mez __ ""
    hay -- di mo -- ri gü -- müş __ ger -- da -- nı
    % beyogluIki
    Bey -- oğ -- lu __ Bey -- oğ -- lu __ Ser -- ars -- lan su -- yu
    % cifteTabanca
    Çif -- te ta -- ban -- ca -- mı __ çek -- dım al -- ma -- dı __ ah __
    et -- ra -- fı -- ma bak -- dım __ kim -- se kal -- ma -- dı
    % nazliYarden
    Naz -- lı yar -- den bi -- le __ im -- dad gel -- me -- yor __ ah __
    im -- da -- dı -- me ye -- tiş __ a -- man Bey -- oğ -- lu
    % beyogluSon
    Bey -- oğ -- lu __ Bey -- oğ -- lu __ Ser -- ars -- lan su -- yu __
  }
}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markuplist {
  \vspace #1
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      \bold "Adana destanı"
      \vspace #0.3
      "Tavlada beslerler bir saçı doru"
      "Alnıma yazılmış mevlânın yolu"
      "Adana içinde Şah Murad suyu"
      "Sular da arzu ider Beyoğlu deyu"
      "Beyoğlu Beyoğlu Serarslan suyu"
      \vspace #1
    }
    \column {
      \bold " "
      \vspace #0.3
      "Adana içinde yalçın kayalar"
      "Evvel atlı gider sonra yayalar"
      "İşte geldi beyler ile ağalar"
      "Onlar da arzu ider Beyoğlu deyu"
      "Beyoğlu Beyoğlu Serarslan suyu"
      \vspace #1
    }
  }
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      \bold " "
      \vspace #0.3
      "Çifte tabancamı çaktım almadı"
      "Etrafıma baktım kimse kalmadı"
      "Nazlı yardan bile imdad gelmeyor"
      "İmdadıma yetiş Beyoğlu"
      "Beyoğlu Beyoğlu Serarslan suyu"
      \vspace #1
    }
    \column {
      \bold "Kasab havası"
      \vspace #0.3
      "Tunada çırpar bezini"
      "Kim sevmez Bulgar kızını"
      "Öpeydim elâ gözünü"
      "Kim sevmez gümüş gerdanı"
      \vspace #1
    }
  }
}

usulcreate = {
  %\sofyanPattern
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\GerdaniyeText \KocekTakimiText}
  titleLC = \markup {\GerdaniyeTextLC \KocekTakimiTextLC}
  formUC = \KocekTakimiText
  formLC = \KocekTakimiTextLC
  subtitleText = \markup {(Tavlada beslerler bir saçı doru)}
  composername = \markup {\MuzikText \Anonim}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \SofyanText}
  tempopiece = \markup {""}
  musicsource = \markup {"Notaya alan: Cüneyd Kosal"}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 23, 2026"}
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
