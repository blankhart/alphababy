export const slotAt = ({ x, y }) => () => {
  const slot = document.elementFromPoint(x, y)?.closest("[data-word-slot]");
  return slot ? Number(slot.dataset.wordSlot) : -1;
};
