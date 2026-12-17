// Player for the video of a student. The video is generated on the fly by the
// server and browsers cannot seek in such a stream. We thus fetch it ourselves
// and feed the player with the data as it arrives.

(async () => {
  const video = document.getElementById("video");
  const download = document.getElementById("download");
  const status = document.getElementById("status");
  const type = 'video/webm; codecs="av01.0.12M.08"';

  // Returns null when the browser does not support playing while loading.
  async function openBuffer(source) {
    if (!source || !MediaSource.isTypeSupported(type)) return null;
    const opened = new Promise(resolve => source.addEventListener("sourceopen", resolve, { once: true }));
    video.src = URL.createObjectURL(source);
    await opened;
    return source.addSourceBuffer(type);
  }

  function append(buffer, data) {
    return new Promise((resolve, reject) => {
      buffer.onupdateend = resolve;
      buffer.onerror = () => reject(new Error("invalid data"));
      buffer.appendBuffer(data);
    });
  }

  // Browsers drop some of the data when the video is too big.
  function isComplete(buffer) {
    return buffer.buffered.length === 1 && buffer.buffered.start(0) < 1;
  }

  // Play the whole file, from the current position.
  function playFile(url) {
    const { currentTime, paused, playbackRate } = video;
    video.src = url;
    video.currentTime = currentTime;
    video.playbackRate = playbackRate;
    if (!paused) video.play();
  }

  try {
    const response = await fetch(location.pathname + "/stream");
    if (!response.ok) throw new Error(await response.text());

    const source = window.MediaSource ? new MediaSource() : null;
    let buffer = await openBuffer(source);
    if (buffer) status.textContent = "Generating the video, the beginning can already be played...";

    const chunks = [];
    const reader = response.body.getReader();
    for (;;) {
      const { done, value } = await reader.read();
      if (done) break;
      chunks.push(value);
      if (buffer) {
        try {
          await append(buffer, value);
        } catch (e) {
          console.warn("Cannot play while loading, waiting for the whole video:", e);
          status.textContent = "Generating the video, this can take some time...";
          buffer = null;
        }
      }
    }

    const url = URL.createObjectURL(new Blob(chunks, { type: "video/webm" }));
    if (buffer && isComplete(buffer)) source.endOfStream();
    else playFile(url);
    download.href = url;
    download.hidden = false;
    status.hidden = true;
  } catch (e) {
    status.textContent = "Could not load the video: " + e.message;
  }
})();
