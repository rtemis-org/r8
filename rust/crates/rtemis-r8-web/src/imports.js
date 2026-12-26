// What the module asks of the page's script, which gives each as a member of the module.
addToLibrary({
  // Takes a document, `length` bytes of UTF-8 at `text`. The page's `send()` keeps it, for
  // example by posting it to the page, and calls no function of the module: such a call
  // gets an error message for an answer.
  r8_web_send: function (text, length) {
    Module["send"](UTF8ToString(text, length));
  },
  r8_web_send__deps: ["$UTF8ToString"],
  // Takes `length` bytes, which stand at `at` among the `total` bytes of the arrays of a
  // call. The page's `take()` copies them: a later call can move the module's memory.
  r8_web_take: function (bytes, length, at, total) {
    // A place past 2 GB arrives as a negative number.
    var from = bytes >>> 0;
    Module["take"](HEAPU8.subarray(from, from + (length >>> 0)), at >>> 0, total >>> 0);
  },
  // Fills `length` bytes with those from `at` on of the arrays that the page gives a call,
  // which the page's `give()` copies.
  r8_web_give: function (bytes, length, at) {
    var from = bytes >>> 0;
    Module["give"](HEAPU8.subarray(from, from + (length >>> 0)), at >>> 0);
  },
  // Whether the page asks to stop the statement that runs, which clears the question.
  // `stop` is an Int32Array over shared memory, which another thread sets to 1.
  r8_web_stop_asked: function () {
    var stop = Module["stop"];
    return stop ? Atomics.exchange(stop, 0, 0) : 0;
  },
});
