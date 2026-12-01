// Types an X into the Caret example's field, between its second and third
// characters, as a reader typing in the middle of the text does: the
// field's value changes, the caret is put after the X, and an input event
// is dispatched. Returns how many rows of the long render's filler were on
// the page then, so the test can tell whether the render was under way.
function halogen_caret_type() {
  const field = document.querySelector('.caret-field');
  const rows = document.querySelectorAll('.caret-filler li').length;
  if (!field) return -1;
  field.setRangeText('X', 2, 2, 'end');
  field.dispatchEvent(new Event('input', {bubbles: true}));
  return rows;
}

// Dispatches a keydown of Shift to the Caret example's field, which changes
// nothing in it.
function halogen_caret_press() {
  const field = document.querySelector('.caret-field');
  if (!field) return -1;
  field.dispatchEvent(new KeyboardEvent('keydown', {key: 'Shift', bubbles: true}));
  return 0;
}

// Calls release, which lets the Caret example's waiting action go on and
// returns once that action's long render has begun and been preempted, and
// then, in the same task, types into the field as halogen_caret_type does.
// The promise gives the number of filler rows halogen_caret_type found.
function halogen_caret_release_then_type(release) {
  return new Promise((resolve) =>
    setTimeout(() => {
      release(null);
      resolve(halogen_caret_type());
    }, 0),
  );
}
