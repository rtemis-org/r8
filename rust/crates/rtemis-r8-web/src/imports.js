// What the module asks of the page's script, which gives both as members of the module.
addToLibrary({
  // Takes a document, `length` bytes of UTF-8 at `text`. The page's `send()` keeps it, for
  // example by posting it to the page, and calls no function of the module: such a call
  // gets an error message for an answer.
  r8_web_send: function (text, length) {
    Module["send"](UTF8ToString(text, length));
  },
  r8_web_send__deps: ["$UTF8ToString"],
  // Whether the page asks to stop the statement that runs, which clears the question.
  // `stop` is an Int32Array over shared memory, which another thread sets to 1.
  r8_web_stop_asked: function () {
    var stop = Module["stop"];
    return stop ? Atomics.exchange(stop, 0, 0) : 0;
  },
});
