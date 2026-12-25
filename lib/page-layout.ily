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

% The bottom of every page. The copyright notice is on the left, for scores that have one.
% In the margin on the right is the license and where the score comes from. That line takes up
% no room, so that it never moves the music. The last line of the notice is level with it.
%
% The license covers our engraving and not the music. A score with its own copyright notice
% follows that notice, so there the license is left out.
%
% The text is here and not in the Scheme code below, where LilyPond on Linux can't read
% characters such as the dot.
repositoryLink = \markup \with-url "https://github.com/phaedon/modal-music-treasury"
  "github.com/phaedon/modal-music-treasury"
licenseAndRepositoryLinks = \markup \concat {
  \with-url "https://creativecommons.org/licenses/by-nc/4.0/" "Engraving: CC BY-NC 4.0"
  "  ·  "
  \repositoryLink
}

#(define-markup-command (page-footer layout props) ()
   #:properties ((header:copyright #f))
   (interpret-markup layout props
     #{
       \markup \combine
       #(if header:copyright
            (let ((notice #{
                    \markup \general-align #Y #DOWN \column {
                      \vspace #1
                      \abs-fontsize #9 #header:copyright
                    }
                  #}))
              #{ \markup \with-dimensions-from #notice \translate #'(0 . -1.9) #notice #})
            #{ \markup \null #})
       \with-dimensions #'(0 . 0) #'(0 . 0)
       \translate #'(0 . -1.5)
       \fill-line {
         \null
         \with-color #(rgb-color 0.45 0.45 0.45) \abs-fontsize #7
         #(if header:copyright repositoryLink licenseAndRepositoryLinks)
       }
     #}))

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
  oddFooterMarkup = \markup \page-footer
  evenFooterMarkup = \oddFooterMarkup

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
