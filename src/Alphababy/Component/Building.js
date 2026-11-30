export const slotAt = ({ x, y }) => () => {
  const slot = document.elementFromPoint(x, y)?.closest(".word-builder [data-word-slot]");
  return slot ? Number(slot.dataset.wordSlot) : null;
};

export const focusTile = (letter) => () =>
  document.querySelector(`.word-builder [data-word-tile="${CSS.escape(letter)}"]`)?.focus();
