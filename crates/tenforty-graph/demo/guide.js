function openSharedReturn() {
  const scenario = location.hash.slice(1) || location.search.slice(1);
  const parameters = new URLSearchParams(scenario);
  if (
    scenario === "calculator" ||
    ["year", "jurisdiction", "filing_status", "w2_income"].some((key) =>
      parameters.has(key),
    ) ||
    location.hash.includes("=")
  ) {
    // Existing scenario links put private inputs in the fragment.
    location.replace(
      "calculator.html" + (scenario === "calculator" ? "" : "#" + scenario),
    );
  }
}
window.addEventListener("hashchange", openSharedReturn);
openSharedReturn();
const statusMessage = document.getElementById("status");
let hideStatus;
for (const button of document.querySelectorAll("[data-copy]")) {
  button.addEventListener("click", async () => {
    const question = document.getElementById(button.dataset.copy);
    try {
      await navigator.clipboard.writeText(
        question.textContent.trim().replace(/\s+/g, " "),
      );
      statusMessage.textContent = "Question copied. Paste it in your chat.";
    } catch {
      const range = document.createRange();
      range.selectNodeContents(question);
      const selection = window.getSelection();
      selection.removeAllRanges();
      selection.addRange(range);
      statusMessage.textContent =
        "Question selected. Use your device’s Copy command.";
    }
    clearTimeout(hideStatus);
    hideStatus = setTimeout(() => {
      statusMessage.textContent = "";
    }, 4000);
  });
}
