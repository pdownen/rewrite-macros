Scheme 2025 Paper #4 Reviews and Comments
===========================================================================
Paper #4 Rewriting Macros on the Fly: A Modular Approach to Administrative
Reduction During Expansion


Review #4A
===========================================================================

Overall merit
-------------
4. Accept

Reviewer expertise
------------------
3. Knowledgeable

Paper summary
-------------
This paper presents a step by step method for reducing the number of
administrative reductions in a macro-based continuation passing style
transformation. The paper summarizes the problems with a naive transformation,
then slowly introduces how a monad based approach with macros unlocks the
ability to detect administrative reductions. Using this observation, the authors
present how the final macros can be extended with rewrite rules to reduce the
number of reductions using a lookup table. They measure the height, atoms, and
tokens of the resulting cps'd programs and find a significant reduction compared
to the naive implementation.

Comments for authors
--------------------
Overall I like this paper, and I think it's well written and a fun read. I
laughed aloud reading the "Unacceptable!" after showing the naive cps transform
in section 2.1, and the "Yuck" exclamation in response to special casing. I
think it makes for a good introduction to the problems with CPS transformations
and is a good example of nice, iterative macro design.

The only weaknesses or extensions I may want to see (or, in reality, what you
may want to consider if you'd like to expand on this work) is the following:

1. The paper starts off discussing program transformations in general, but in
   reality focuses exclusively on CPS. Do you forsee this method working for
   other program transformations? Could the observations in the paper be helpful
   in general macro design?

2. Code size feels strange to me to measure, since in principle code golf does
   not necessarily make programs more clear, so not sure of how effective of a
   measure it really is. Was there any reason to pick height, atoms, and tokens
   in particular? It seems arbitrary and might be worth commenting on in a final
   version. Perhaps it is worth exploring related work on code size and how it
   relates to cognition/human understanding. A more effective measure I would
   find more relatable/compelling would be to measure the number of
   administrative reductions reduced, since my understanding of the paper is
   that the rewriting combination of macros does not result in full
   normalization.


Minor comments:

Since the submission is not in the `review` subformat, low-level comments are
harder to give (for future reference, include review in the options to acmart),
but here's a few :)

1. Percentage sign appears before the numbers at the end of the Introduction section.

2. pg. 7 Section 4.1 (after (return x k)) should be (after (return x) k) I believe?



Review #4B
===========================================================================

Overall merit
-------------
4. Accept

Reviewer expertise
------------------
3. Knowledgeable

Paper summary
-------------
This manuscript discusses a general technique for developing macros that are
compositional and eliminate administrative reductions. Two of the goals are to
make expanded code more readable and to make macros more extensible. This
achieved by cleverly rewriting syntax containing administrative reductions
during macro expansion when these become visible. The result is a modular macro
that allows for programmers to add their own rewriting rules. The well-known CPS
transformation is used to illustrate the developed technique. The performance of
the simplifications obtained is measured using static properties of the
generated code: height, atoms, and tokens. The rationale is that the static
properties are a measure of readability and, ultimately, ease of debugging. Two
experiments are described: one using the examples that appear in the article and
another using macros developed using the same technique for copatterns. On the
three used static properties, the macros using the proposed technique
significantly outperform a naive implmentation.

Comments for authors
--------------------
The presentation of the macros is clear and very elegant. It not a hyperbole to
say that even someone with no real knowledge of Racket macros can follow the
described implementation. The CPS transformation in Section 2 is very clear. The
motivation for the transformations described in Section 3 are clear and also
elegantly presented. The jewel of the paper is Section 4, where the rewrite
rules for eliminating administrative steps are brought to bear. The extensible
macros of Section 5 are clever and elegant. The weakest part of the paper is the
evaluation in Section 6, because you report data on toy examples.

In general, I very much enjoyed this paper and I am happy to recommend it for
publication. I do have a few comments to improve the manuscript and a few
questions:

Section 5 is based on "each rewriting rule is phrased in highly similar way."
Was this so from the beginning or did you realize midstream that such phrasing
would be helpful? If you realized it midstream, it would be nice to hear how you
came to that realization.

In Section 6, you present data collected from the small examples used in the
paper. Why? I do not believe this strengthens your paper. In fact, it feels a
bit incongruent when compared to the other experiment based on
copattern-matching. I would consider removing the data from the small examples.

The treatment of related work is a bit thin. This section ought to compare and
contrast with work done by others to eliminate administrative reductions in the
CPS transformation. You state that the approach described is between the two
major trends in CPS transformation. Kindly place it more concretely for the
reader. How did the two major trends influence your work?

Finally, if I understand correctly, the manuscript suggests that this approach
or a very similar one is not how the CPS transformation is done in Racket. This
is a bit surprising. The related work section ought to also compare and contrast
along these lines.


Minor comments:

Is there a reason for "%" before the number?

Avoid emotional exclamations: Unacceptable! It's cute, but not entirely professional.

The last like is --> The last line is

in figure 1 --> in Figure 1 (i.e., use \Cref)

put (define ex3* ...) in a Figure.

we would have to change the definition of after add new rules for more special cases
->
we would have to change the definition after by adding new rules for more special cases.

Yuck --> This is not ideal/modular/extendable/....
