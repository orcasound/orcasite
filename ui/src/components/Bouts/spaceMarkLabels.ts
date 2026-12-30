type Mark = { value: number; label?: string };

/**
 * Leaves out the labels of slider marks that would overlap.
 *
 * Going from left to right, a mark keeps its label only if it is at least
 * `minGapPx` from the last mark that kept one. Every mark keeps its tick, and
 * the marks stay in the order given. Before the slider's width is known
 * (`widthPx` of 0), every label is kept.
 */
export function spaceMarkLabels<M extends Mark>(
  marks: M[],
  max: number,
  widthPx: number,
  minGapPx: number,
): M[] {
  if (widthPx <= 0 || max <= 0) return marks;
  const pxPerUnit = widthPx / max;
  const labelled = new Set<M>();
  let lastPx = -Infinity;
  for (const mark of [...marks].sort((a, b) => a.value - b.value)) {
    const px = mark.value * pxPerUnit;
    if (px - lastPx < minGapPx) continue;
    labelled.add(mark);
    lastPx = px;
  }
  return marks.map((mark) =>
    labelled.has(mark) ? mark : { ...mark, label: undefined },
  );
}
