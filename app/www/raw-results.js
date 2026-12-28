/* Copy only the current, escaped report text; never evaluate uploaded content. */
document.addEventListener("click", async function (event) {
  const button = event.target.closest(".raw-copy");
  if (!button) return;
  const panel = button.closest(".raw-results");
  const status = panel.querySelector(".raw-copy-status");
  const text = panel.querySelector("#raw-r-output").textContent +
    "\n\nTechnical details\n\n" + panel.querySelector("#raw-r-technical").textContent + "\n";
  button.disabled = true;
  let copied = false;
  try {
    if (navigator.clipboard && window.isSecureContext) {
      await navigator.clipboard.writeText(text);
      copied = true;
    }
  } catch (_) { /* Try the user-initiated selection fallback below. */ }
  if (!copied && panel.isConnected) {
    const field = document.createElement("textarea");
    field.value = text;
    field.style.cssText = "position:fixed;left:-9999px;top:0";
    document.body.appendChild(field);
    field.select();
    try { copied = document.execCommand("copy"); } catch (_) { /* Show download alternative. */ }
    field.remove();
    button.focus();
  }
  if (panel.isConnected) {
    status.textContent = copied ? "คัดลอกแล้ว" : "คัดลอกไม่ได้ กรุณาดาวน์โหลด .txt หรือเลือกข้อความเพื่อคัดลอก";
    button.disabled = false;
  }
});
