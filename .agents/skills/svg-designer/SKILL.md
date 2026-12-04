---
name: svg-designer
description: Use when drawing or redesigning a static SVG diagram, chart, or illustration, including fixing clipped labels, weak contrast, or a confusing composition. Not for SVG parser work or raster image generation.
---

# Design for the displayed size

Start with what the reader should understand or feel. Choose a composition that expresses it: a timeline for timing, a shared junction for convergence, a common baseline for comparison. An illustration may need a silhouette and negative space rather than boxes. Choose one focal point. Keep the requested facts, labels, and relationships; decoration must not change their meaning.

## Lay out the content before drawing its frame

- Pick the intended reading size and the real copy first. Check the scale at which the whole drawing will fit: Ende’s default inline preview is at most 440 × 360 px and can be narrower. At 440 px wide, 16-unit type on an 800-unit drawing is only 8.8 px. Aim for body text around 12 px or larger at the smallest intended reading size; changing the viewBox alone does not buy space.
- Fit each container to its longest line **plus padding on both sides**. Budget height for every baseline, ascenders, descenders, and bottom padding. SVG text does not wrap automatically: break lines at meaningful boundaries using positioned text or tspans. Measure with the intended font and weight when possible; character counts are not glyph widths. Leave slack for fallback fonts.
- If a label is tight, reflow it, widen the column, or change the composition. Don’t clip the last glyph, squeeze the letters, drop required copy, or shrink the whole diagram to keep a box. Align related labels to shared edges or baselines; use a small repeatable spacing unit, with larger gaps between unrelated groups. Reserve lanes for connectors and room for arrowheads.
- Let scale, weight, and whitespace establish the reading order. Give color a job (e.g. distinguish inputs from their destination); don’t rely on hue alone. Set text fill explicitly on colored surfaces and keep shape strokes off text. Aim for at least 4.5:1 contrast for normal text and 3:1 for large text, against its actual background.

## Inspect before handing it over

Use Ende’s existing standalone static SVG artifact format; keep fonts and assets local to the renderer, with a generic font fallback. When a render is available, inspect the **actual image**, at reading size and inline size. Read every label through its last glyph. Check its ink against the padded container and canvas, including transformed groups; follow each connector to its target. Check the intended focal point at a glance. Fix what fails and recheck at the same size.

Without a preview, check coordinates, line lengths, padding, contrast, and scaled type conservatively. Don’t claim a render or a measured fit you didn’t obtain. Deliver the requested artwork, not the checklist. For comparing versions of this skill, see [the evaluation card](EVALUATION.md).
