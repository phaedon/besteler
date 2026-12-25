%% The page: paper size, fonts, bar numbers, title block and running header.
%%
%% By Adam Good.

\version "2.26.0"

\layout {
  \context {
    \Score
    % Small bar numbers at the start of each line. They take up no room, so that they
    % never move the music or add a page. A number in brackets means that the line goes on
    % with a bar from the line before, as in long usuls.
    barNumberVisibility = #first-bar-number-invisible
    \override BarNumber.font-size = #-3
    \override BarNumber.outside-staff-priority = ##f
    \override BarNumber.Y-extent = #empty-interval
    \override BarNumber.vertical-skylines = ##f
  }
}

\paper {
  % Bazel also makes A4 versions, by defining paperSize before the score.
  #(set-paper-size (if (defined? 'paperSize) paperSize "letter"))

  property-defaults.fonts.serif = "Times"
  property-defaults.fonts.sans = "Times"
  property-defaults.fonts.typewriter = "Times"

  indent = 0

  % The title and page number, on every page but the first.
  oddHeaderMarkup = \markup \fill-line {
    \unless \on-first-page \line {
      \fromproperty #'header:titleLC "- p" \fromproperty #'page:page-number-string
    }
  }
  evenHeaderMarkup = \oddHeaderMarkup
  oddFooterMarkup = ##f

  % The title and subtitle, with the usul, tempo and source on the left, and the composer
  % and poet on the right.
  bookTitleMarkup = \markup \column {
    \fill-line { \fontsize #6.5 \fromproperty #'header:titleUC }
    \fill-line { \fontsize #0.5 \fromproperty #'header:subtitleText }
    \fill-line {
      \column {
        \left-align { \fontsize #-1 \fromproperty #'header:usulname }
        \left-align {
          \fontsize #-1 \fromproperty #'header:tempopiece
          \fromproperty #'header:musicsource
        }
      }
      \column {
        \right-align { \fontsize #-1 \fromproperty #'header:composername }
        \right-align { \fontsize #-1 \fromproperty #'header:poetname \hspace #0 }
      }
    }
  }
}
