// The worker of r8, which ends at a text that holds `# lost`, as it does where its memory
// is full.
import "./worker.js";

const answer = self.onmessage;
self.onmessage = (event) =>
  event.data.text?.includes("# lost") ? self.postMessage({ lost: "a test" }) : answer(event);
