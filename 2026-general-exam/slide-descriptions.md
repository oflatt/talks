General exam slides

AI: try to avoid extra text besides what I say to add, mostly we want polished animations like those in the eggcc talk.

Follow this guide: <https://www.oflatt.com/vibe-coding-pict-slides.html>

Let's have one thing appear at a time, so very fine grained. Also we don't want things disappearing usually, my slide style is to only add things to slides until they are done, then move on to the next slide. If an example or something persists between two slides you can wipe everything else away but that during the transition, the way eggcc talk does.

This time let's not have slide titles at all and just use the full space for visuals.

Be careful with laying out bubbles, try to make them naturally attached to what they should be attached to, point to center of things, and not crowd each other.

Refer to the general exam report in the thesis folder.

Title slide- "Egraphs for Everything"

- Oliver Flatt

Example e-graph slide

- Classic example with multiplication and shift left.
- First introduce the egglog program line by line in the notation used by extended egraph paper. We need to decide if we render with latex or manually lay out the math. We could use the latex math racket package but idk if that works with the write out animations we have….
- The line by line showing the egglog program should have bubble pop ups
  - "Initial program"
  - "Rewrite rules"
  - "Schedule"
- Then we run the egglog program, showing the e-graph evolving with smooth magic move animations and write out the way eggcc talk does it
- Use dotted lines to connect terms, don't draw e-classes.
- Green pop up bubble at the end- e-graphs explore a large space of equivalent programs

E-graphs used in practice

Audio: "here are a collection of projects currently using e-graphs. One thing to notice is they are from a variety of domains… But another thing about these use cases is that because they deal with real programs, they normal e-graphs are not enough and they need extensions. Some of these programs are high assurance and require proofs to explain their results or to perform verification…. This leads to the thesis statement I'm proposing in this general exam"

Take slide of logos from eggcc talk

- Pop up bubble- all require e-graph extensions
- This time we want to emphasize different features needed by different use cases
  - "Require proof production"- multi bubble pops up, point to the tools that need proofs
  - "Effectful programs"
  - "Programs with binding"
  - "Rewrites require analysis and multipatterns"

Example program slide

We need an example of an effectful program with binding and an optimization requiring some sort of analysis. The example in overview of extended egraph paper is almost right, but it doesn't have effects. The idea is to show this program, then show it being optimized with an arrow to the optimized version of the program on the right. Then we can have a pop up bubble for the "proof" that says "by nameofoptimization rule, with side condition …."

Let's brainstorm this example together. We won't actually show this program in e-graph since it might be complicated.

Could also be multiple steps of optimization, like first an alpha equivalence step, then an optimization requiring analysis / involving effects.

Would be nice if our saulshanabrook/egglog-encoding fork makes this a runnable example as well. We should see if the effectsafe extraction annotations in egglog experimental work with this fork, might need to move that over.

Thesis statement slide

Audio: "\[thesis statement\]... This thesis is about saying that egraphs are good for a variety of situations, but the real challenge is showing they are practical by overcoming the challenges that come up in practice. And this means implementing all the extensions needed by real programs"

- Just plain text of the thesis statement from the report (see thesis folder)
  - Want to bold that they are practical and beneficial
- Pop up bubble pointing to the text: e-graphs are ready for everything

Outline slide

"For the rest of this talk we'll discuss the work I've already done to show that e-graphs practical for general programs. We'll start with one of the bigger challenges, supporting effectful programs. Then we'll widen our view and consider many more extensions that are needed. It turns out that combining all these extensions together is a real challenge, and I'll talk about how we tackle that problem and propose a new way to implement e-graph extensions. Finally we'll talk about what remains to realize this vision of e-graphs for everything, my proposed work on a framework for building verified optimizers."

- Outline slide kind of like eggcc's outline slide
- Outline bullets
  - Supporting effectful programs (OOPSLA 2026)
  - Extensions via Compilation (Under Submission)
  - Verified optimizer framework (Future work)

Next is a mini version of the eggcc talk

- Start with the update example slides
- Then show the next slide with the flow chart with effect safe extraction
- Then skip to the evaluation slides
  - Put the entire eggcc talk as backup slides at the end.

Extensions via compilation (outline slide shifts)

Ideal flow chart slide

" Now that we've tackled the problem of effects, let's expand our perspective to the rest of the problems I mentioned before…."

Show flow chart from eggcc talk again to start with.

- Pop up in corner- ideal e-graph pipeline? With thinking robot emoji
- New bubble appears in pipeline- proof production
- New bubble appears- proof checker, with check mark appearing on it like it checked the proof
- New bubble pointing to the run rules- +expressive rules using analysis and multipatterns
- New bubble pointing to the program- +binders

E-graph Landscape in 2025 slide (we do need a slide title for this one)

Egg column

- Analysis
- Multipatterns (Slow)
- Proof production
- Pop up- + proof minimization (FMCAD 2022)
- Pop up- proofs don't support multipatterns or analysis
- Pop up "XXX lines of rust"

Slotted e-graph column

- Analysis <- pop up with "does not support binders"
- Single-pattern rewrites
- Proof production <- pop up with "supports binders"
- Binders
- Pop up "XXX lines of rust"

Egglog column

- Analysis
- Fast Multipatterns
- Pop up "XXX lines of rust" (this one in red)
- This project:
  - +proof production
  - +binders
  - +effect-safe extraction

Architecture slide-

Audio: "It turns out to make all of these things work together with egglog we need to entirely rethink the architecture of the e-graph. Here's the traditional egraph architecture. It has a central runner that controls the datastructure. Then it has a bunch of very interconnected core components…."

replicate figure 1 from the extensions paper and have it animated nicely. First show the left side, each component of the e-graph individually showing up, then show the legend and animate the colors coming in. Then show the right side, and then show the colors for the right side. Let's actually have the congruence pass not show up on the right side right away. Then we'll have a separate magic move step for the congruence pass showing up, and a new bubble pointing to it saying "implements congruence closure!".

Layers of irs

- Let's have a slick transition where we zoom in on the names of the IRs we have in the pipeline
- Then we have new bubbles explaining what each of the irs is
  - First a bubble pointing to egglog with proofs ("Equality reasoning and proof production")
  - Then a bubble pointing to the slotted version ("Binder support")
  - Then a bubble pointing to after congruence pass ("No equality reasoning- similar to datalog")
  - Then a bubble pointing to after proof pass ("No built-in proof production")

Returning to first example

Show the original egglog program from the beginning and it's e-graph.

Bubble pops up- equality edges become explicit terms

Then let's animate all the dotted edges becoming Eq terms one by one.

New bubble pops up- Eq edges are inefficient

Animation of Eq terms becoming UF terms, and UF terms pointing to leaders of each e-class.

Then on the next slide we'll show how the program gets lowered by the congruence pass step by step and what the e-graph looks like as we run that version of the program.

Then we can also add ProofTrace terms to the rhs of rules, and I can say in audio that these let us reconstruct a proof.

Back to outline slide, transitioning to verified compiler. For this section refer to the thesis folder for the general exam report.

Show the architecture slide yet again, where we left off

- New bubble- who checks the checker?
  - Lean logo appears in next epoch in that bubble.

Lean code example

- Show our egglog running example again on the left
- Then show lean code on the right- rewrite rules become theorems and then at the bottom we still call out to egglog with our input program and schedule. Then we call the checker.
  - Bubble "Want automatically: " then the theorem that the output of this is equal to the input program we passed it.

Timeline side- (see general exam report, make it look nice and animated)

Title slide again and questions? bubble.