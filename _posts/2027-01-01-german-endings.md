---
layout: post
title: "German declension, “eroded” forms"
date: 2027-01-01
---

<style>
.mark, .mark-table, .examples tr > :nth-child(2) {
  color: light-dark(#d83748, #ff969d);
}
.agree, .agree-table, .examples tr > :nth-child(3) {
  color: light-dark(#0077d0, #82c8ff);
}
article { --eroded-color: light-dark(#e9ae0b, #ffdb59); }
.eroded, .examples tr > :first-child {
  color: var(--eroded-color);
}
.mark, .agree, .eroded { font-weight: bold; }

.endings {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(min(100%, 17em), 1fr));
  gap: 1.5em;
  margin: 1.5em 0;
}
.endings figure {
  margin: 0;
  border: 1px solid color-mix(in srgb, currentColor 32%, transparent);
  border-radius: .4rem;
  overflow: hidden;
}
.endings figcaption {
  text-align: center;
  font-size: 1.25rem;
  font-weight: bold;
  padding: .3rem;
  background: color-mix(in srgb, currentColor 8%, transparent);
}
.endings table {
  width: 100%;
  table-layout: fixed;
  border-spacing: 0;
  padding: .5rem .65rem;
  font-size: 1.25em;
  line-height: 1.6;
}
.endings th { padding: 0 0 .3rem; font-size: .75rem; font-weight: 500; }
.endings td { padding: 0; }
.endings th:first-child { width: 6rem; }
.endings td:first-child { color: var(--color-text); font-size: 1rem; }
.endings .box { position: relative; isolation: isolate; }
.endings .box::before {
  content: "";
  position: absolute;
  z-index: -1;
  inset: 50% auto auto 50%;
  transform: translate(-50%, -50%);
  width: 1.3em;
  height: 1.4em;
  border: 2px dotted var(--eroded-color);
  background: color-mix(in srgb, light-dark(var(--eroded-color), gold) 16%, transparent);
}
.endings .double::before { height: 3em; margin-top: .8em; }
.endings ul {
  hyphens: auto;
  margin: 0 .65rem;
  padding: .6rem 0 .75rem 1.1rem;
  border-top: 1px solid #8885;
  color: var(--color-text);
  font-size: .9rem;
}
.endings li + li { margin-top: .3rem; }

.examples { border-collapse: collapse; width: 100%; }
.examples td { padding: .4em .3em; }
.examples td:not(:last-child) { text-align: center; }
.examples tr > :last-child { padding-left: 1em; }
.examples tr { border-bottom: 1px solid #8885; }
@media (max-width: 30em) {
  .examples { font-size: .875em; }
  .examples td { padding-inline: .15em; }
  .examples tr > :last-child { padding-left: .5em; }
}
</style>

At [40c3](https://events.ccc.de/congress/2026/) I had a fantastic time but also found my fight-or-flight response activated once again by the German declension system. It made me remember this compact summary I made for myself:

<div class="endings">
<figure class="mark-table" markdown="1">
<figcaption id="mark-title">mark</figcaption>

{:aria-labelledby="mark-title"}
|            | masc | fem | neut | plu |
|------------|:----:|:---:|:----:|:---:|
| nominative | <span class="box">r</span> | e | <span class="box double">s</span> | e |
| accusative | n | e | s | e |
| dative     | m | r | m | n |
| genitive   | s | r | s | r |

* Endings for *der* (and *dieser*, *jeder*…)
* Also for *ein* (and *kein*, *mein*…), but in the yellow boxes the ending has <span class="eroded">eroded</span> away. (<span class="eroded">ein</span> Buch)

</figure>
<figure class="agree-table" markdown="1">
<figcaption id="agree-title">agree</figcaption>

{:aria-labelledby="agree-title"}
|            | masc | fem | neut | plu |
|------------|:----:|:---:|:----:|:---:|
| nominative | e | e | e | n |
| accusative | n | e | e | n |
| dative     | n | n | n | n |
| genitive   | n | n | n | n |

* Endings for adjectives when something else is already **marking** case.

</figure>
</div>

1. Generally, articles like to take the **mark** forms, and any following adjectives take the corresponding **agree** forms.
2. When there is no article, then the job of **marking** case moves to the adjective. (<span class="mark">einem</span> <span class="agree">guten</span> Wein → <span class="mark">gutem</span> Wein)
3. When an *ein*-like article’s ending has <span class="eroded">eroded</span> away, the adjective takes over the job of **marking** case, too. (<span class="mark">der</span> <span class="agree">gute</span> Wein → <span class="eroded">ein</span> <span class="mark">guter</span> Wein)

One tricky exception: in the masculine and neuter genitive, the noun itself generally gets -(e)s, so it's already doing the job of **marking** the case. So the adjective gets to simply **agree**: <span class="agree">guten</span> <span class="mark">Weins</span>, <span class="agree">kalten</span> <span class="mark">Wassers</span>.

Some examples:

{:.examples}
|     | dem   |       | Wein | *dem* **marks** case |
|     | dem   | guten | Wein | → adjectives get **agree** ending *-en* |
|     | gutem |       | Wein | no article → *gut* must now **mark** the dative |
|     | einem |       | Wein | *einem* **marks** case |
|     | einem | guten | Wein | → adjectives get **agree** ending *-en* |
| ein | guter |       | Wein | but *ein* is eroded, so *gut* must **mark** |
|     |       | guten | <span class="mark">Weins</span> | genitive exception! not *\*gutes Weins* |

By the way, it seems linguists call my mark/agree distinction *strong* and *weak* declension.
