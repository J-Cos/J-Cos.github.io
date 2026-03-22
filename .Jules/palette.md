## 2024-05-18 - Improve Accessibility of Markdown Images and PDF Links
**Learning:** For a portfolio site, images need descriptive alt text (not just the filename) and non-HTML links should explicitly mention their filetype to avoid surprising users when they click a link that initiates a download. Markdownlint rule MD022 requires headings to have blank lines around them.
**Action:** When adding images, explicitly provide alt text. When adding non-HTML links, include the file type, e.g. `[CV (PDF)]`. Ensure heading spacing meets markdownlint rules.
