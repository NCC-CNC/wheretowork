// Show readable messages when file uploads fail.
//
// When an upload fails, Shiny displays the error in the file input's progress
// bar (and marks it with the "progress-bar-danger" class). This error is
// either:
// - "Maximum upload size exceeded", when a file is larger than
//   shiny.maxRequestSize (checked before the upload starts), or
// - the body of the server's response, which is a raw HTML error page if the
//   request is rejected by a reverse proxy (e.g., nginx returning
//   "413 Request Entity Too Large" when a file is larger than
//   client_max_body_size), or
// - jQuery's status text ("error", "timeout", "abort") if the body is empty.
// This script replaces such errors with short, readable messages.
$(function() {
  // format upload size limit (MB) for display
  function limitText() {
    var limit = window.wtwUploadSizeLimit;
    if (typeof limit !== "number" || !(limit > 0)) return "";
    return limit >= 1024 ? +(limit / 1024).toFixed(1) + " GB" : limit + " MB";
  }

  // define message for an error, or null to leave it unchanged
  function message(text) {
    var isHtml = /^\s*</.test(text);
    var code = isHtml ? (text.match(/<title>\s*(\d{3})/i) || [])[1] : null;
    if (text === "Maximum upload size exceeded" || code === "413") {
      var limit = limitText();
      return "File too large" +
        (limit ? " (maximum " + limit + " per file)" : "");
    }
    if (isHtml) {
      return "Upload failed (server error" + (code ? " " + code : "") + ")";
    }
    if (["error", "timeout", "abort"].indexOf(text) !== -1) {
      return "Upload failed (connection error)";
    }
    return null;
  }

  // update progress bars when Shiny marks them as failed
  var observer = new MutationObserver(function(mutations) {
    mutations.forEach(function(m) {
      var bar = m.target;
      if (
        !bar.classList.contains("progress-bar-danger") ||
        !bar.closest(".shiny-file-input-progress")
      ) return;
      var msg = message(bar.textContent);
      if (msg) bar.textContent = msg;
    });
  });
  observer.observe(document.body, {
    subtree: true,
    attributes: true,
    attributeFilter: ["class"]
  });
});
