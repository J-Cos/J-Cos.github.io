## 2024-05-24 - Provide descriptive alt text and explicit file type indicators for non-HTML links

**Learning:** Screen readers and assistive technologies require descriptive alt text for images to convey the image's content or function. Using a filename as alt text is an accessibility anti-pattern. Furthermore, explicitly indicating when a link points to a non-HTML document, such as a PDF, informs users before they click, improving predictability and the overall UX, especially on slower connections or smaller screens.

**Action:** Consistently review Markdown and HTML files to ensure images have descriptive alt text rather than fallback filenames. Append an explicit file type indicator (e.g., " (PDF)") to links pointing to non-HTML documents.
