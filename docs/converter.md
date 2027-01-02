# The converter in a blog post

`converter.html` is a page with only a balanced ternary converter on it: a
balance scale, six trits to press and a decimal field, from −364 to 364. It is
published with the rest of the site, and made to be shown in a frame:

```html
<iframe
  class="trit-converter"
  src="https://setun.notthementalist.com/converter.html"
  title="Balanced ternary converter"
  loading="lazy"
></iframe>
```

In React, write `className` instead of `class`.

The frame needs a height, and the blog's color scheme. A page in a frame can't
see the blog's theme switch, but it does follow the `color-scheme` of the frame
around it. These rules are for a blog that is dark unless `data-theme` or the
device says light:

```css
.trit-converter {
  width: 100%;
  height: 25rem;
  border: 1px solid var(--line);
  border-radius: 6px;
  color-scheme: dark;
}
[data-theme="light"] .trit-converter { color-scheme: light; }
@media (prefers-color-scheme: light) {
  :root:not([data-theme="dark"]) .trit-converter { color-scheme: light; }
}
@media (max-width: 34rem) {
  .trit-converter { height: 34rem; }
}
```

The colors are those of notthementalist.com, set at the top of
`modules/web/static/converter.css`.
