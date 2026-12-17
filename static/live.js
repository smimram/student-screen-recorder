// Keep the latest screenshot of a student up to date, without reloading the page.

(() => {
  const url = document.getElementById("link").href;
  const image = document.getElementById("screenshot");
  const caption = document.getElementById("caption");
  let modified = null;
  let message = "";

  async function update() {
    try {
      // The browser only downloads the image again if it was modified.
      const response = await fetch(url);
      if (!response.ok) throw new Error(response.statusText);
      const date = response.headers.get("Last-Modified");
      if (date !== modified) {
        const previous = image.src;
        image.src = URL.createObjectURL(await response.blob());
        await image.decode();
        URL.revokeObjectURL(previous);
        modified = date;
        message = new Date(date).toLocaleString();
      }
      caption.textContent = message;
    } catch (e) {
      console.warn("Could not update the screenshot:", e);
      caption.textContent = message + " (could not update, retrying...)";
    }
    setTimeout(update, 5000);
  }

  update();
})();
