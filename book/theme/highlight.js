(function shikiHighlighting() {
  let shikiModule;

  window.hljs = {
    configure() {
      shikiModule = import("https://esm.sh/shiki@3.4.0");
    },

    /** @param {HTMLElement} block */
    async highlightBlock(block) {
      const lang = [...block.classList.values()]
        .map((name) => name.match(/^language-(.+)$/)?.[1])
        .filter(Boolean)[0];

      if (!lang) return;

      const shiki = await shikiModule;

      const html = await shiki.codeToHtml(block.innerText, {
        lang,
        themes: {
          light: "gruvbox-light-hard",
          dark: "catppuccin-mocha",
        },
        defaultColor: false,
      });

      // Inline code: retain the original element.
      if (block.classList.contains("inline")) {
        const template = document.createElement("template");
        template.innerHTML = html;

        const pre = template.content.querySelector("pre");
        const code = pre.querySelector("code");

        // Preserve the Shiki theme variables.
        block.style.cssText += pre.style.cssText;

        block.innerHTML = code.innerHTML;
        block.classList.add("shiki");

        return;
      }

      // Block code: retain the original behavior.
      block.parentElement.innerHTML = html;
    },

    /**
     * Re-highlight every language-tagged code block in the document.
     *
     * Compatible with mdBook's legacy highlight.js integration, which calls
     * initHighlighting() after updating the page.
     */
    async initHighlighting() {
      const blocks = document.querySelectorAll(
        "pre code[class*='language-'], code.inline[class*='language-']",
      );

      await Promise.all([...blocks].map((block) => this.highlightBlock(block)));
    },
  };
})();
