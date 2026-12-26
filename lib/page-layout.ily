%% The page: paper size, fonts, bar numbers, title block and running header.
%%
%% By Adam Good.

\version "2.26.0"

\layout {
  ragged-right = ##f
  \context {
    \Lyrics
    \override LyricText.font-size = #-0.5
  }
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
% On the first page, the person who wrote the music down signs on the left, above any notice.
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

#(define-markup-command (scribe-line layout props) ()
   #:properties ((header:scribe #f) (header:copyright #f))
   (interpret-markup layout props
     (if header:scribe
         #{
           \markup
           \with-dimensions #'(0 . 0) #'(0 . 0)
           \translate #(cons 0 (if header:copyright 4.5 -1.5))
           \abs-fontsize #9 \italic \line { \ScribeText #header:scribe }
         #}
         empty-markup)))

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

% The composer's name with "Music:" and the years, as scores with a composerfield give them.
% Older ones have all of that in composername.
#(define-markup-command (composer-line layout props) ()
   #:properties ((header:composerfield #f) (header:composername ""))
   (interpret-markup layout props (or header:composerfield header:composername)))

% On every page but the first: the title, the composer's name and the page number.
#(define-markup-command (running-header layout props) ()
   #:properties ((header:composerfield #f))
   (interpret-markup layout props
     (if header:composerfield
         #{ \markup \line {
              \fromproperty #'header:titleLC "-" \fromproperty #'header:composername
              "- p" \fromproperty #'page:page-number-string
            } #}
         #{ \markup \line {
              \fromproperty #'header:titleLC "- p" \fromproperty #'page:page-number-string
            } #})))

\paper {
  % Bazel also makes A4 versions, by defining paperSize before the score.
  #(set-paper-size (if (defined? 'paperSize) paperSize "letter"))

  indent = 0

  oddHeaderMarkup = \markup \unless \on-first-page \fill-line {
    \column { \null \null \running-header }
  }
  evenHeaderMarkup = \oddHeaderMarkup
  oddFooterMarkup = \markup \combine \if \on-first-page \scribe-line \page-footer
  evenFooterMarkup = \oddFooterMarkup

  % The title and subtitle, with the usul, tempo and source on the left, and the composer
  % and poet on the right.
  bookTitleMarkup = \markup \column {
    \fill-line { \fontsize #6.5 \fromproperty #'header:titleUC }
    \vspace #0.2
    \fill-line { \fromproperty #'header:subtitleText }
    \vspace #0.5
    \fontsize #-1 \fill-line {
      \column {
        \fromproperty #'header:usulname
        \fromproperty #'header:tempopiece
        \fromproperty #'header:musicsource
      }
      \right-column {
        \composer-line
        \fromproperty #'header:poetname
      }
    }
    \vspace #0.5
  }
}
