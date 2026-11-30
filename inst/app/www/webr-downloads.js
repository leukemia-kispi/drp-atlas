// Downloads in WebAssembly builds (shinylive): the browser fetches download
// links without the shinylive service worker, so R never answers. Fetch the
// file from the page instead and save it under the name R gives it.
document.addEventListener(
  "click",
  async function (event) {
    var link = event.target.closest("a.shiny-download-link");
    if (!link || link.classList.contains("disabled")) return;
    event.preventDefault();
    event.stopPropagation();
    link.classList.add("is-downloading");
    try {
      var response = await fetch(link.href);
      if (!response.ok) throw new Error("HTTP " + response.status);
      var disposition = response.headers.get("content-disposition") || "";
      var match = /filename\*?=(?:UTF-8'')?"?([^";]+)"?/i.exec(disposition);
      var name = match ? decodeURIComponent(match[1]) : "download";
      var url = URL.createObjectURL(await response.blob());
      var save = document.createElement("a");
      save.href = url;
      save.download = name;
      document.body.appendChild(save);
      save.click();
      save.remove();
      setTimeout(function () { URL.revokeObjectURL(url); }, 10000);
    } catch (error) {
      console.error("Download failed:", error);
      link.title = "Download failed: " + error.message;
    } finally {
      link.classList.remove("is-downloading");
    }
  },
  true
);
