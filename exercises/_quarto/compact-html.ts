// Makes the rendered HTML of a sheet ~540 KB (~40%) smaller. Only visible change: the small
// icon in front of the entries of the "Notebooks" list is gone (2. below).
// Run by `make solhtml` / `make exhtml` (quarto.mk): quarto run _quarto/compact-html.ts <sheet>.html ...
// 1. The theme CSS (Bootstrap, flatly, theme.scss) goes into a <style> block. Pandoc embeds it
//    as a percent-encoded data URI (1.5x its size) because it contains "</" (Quarto's SVG icons);
//    inside <style>, only "</style" would end the block.
// 2. The Bootstrap icon font and its CSS are removed (~330 KB). The sheets use none of its icons
//    but the small one in the "Notebooks" list; the heading link icon is off (anchor-sections in
//    _quarto.yml). Copy button and callout icons are SVGs in the theme CSS and stay.
// A part that is not found (other Quarto version, file already compacted) is left as it is.
const kb = (text: string) => Math.round(new TextEncoder().encode(text).length / 1024);

for (const file of Deno.args) {
  const html = Deno.readTextFileSync(file);
  const kept: string[] = [];
  const theme = html.replace(/<link [^>]*id="quarto-bootstrap"[^>]*>/, (link) => {
    const href = link.match(/href="data:text\/css,([^"]*)"/);
    const css = href ? decodeURIComponent(href[1]) : "</style";
    return /<\/style/i.test(css) ? link : `<style id="quarto-bootstrap">${css}</style>`;
  });
  if (theme === html) kept.push("theme CSS");
  const icons = theme.replace(/<style[^>]*>\s*@font-face \{\s*font-display: block;\s*font-family: "bootstrap-icons";.*?<\/style>/s, "");
  if (icons === theme) kept.push("icon font");
  Deno.writeTextFileSync(file, icons);
  console.log(`compact-html: ${file} ${kb(html)} KB -> ${kb(icons)} KB` +
    (kept.length ? ` (left as is: ${kept.join(", ")})` : ""));
}
