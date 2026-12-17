# Attributes of images and figures written in HTML

## A figure with attributes on the figure, the image and the caption

<figure id="fig-wide" class="wide" data-kind="photo">
  <img src="wide.jpg" id="img-wide" class="rounded" width="300" loading="lazy" title="A title" />
  <figcaption class="small"><p>A wide figure.</p></figcaption>
</figure>

## A figure with a class and a key-value

<figure id="fig-classed" class="wide" data-kind="photo">
<img src="classed.jpg" width="300" />
<figcaption><p>A figure with a class.</p></figcaption>
</figure>

## A figure whose image has its own identifier

<figure id="fig-own-id">
<img src="own-id.jpg" id="img-own-id" alt="An alt" />
<figcaption><p>An image with its own identifier.</p></figcaption>
</figure>

## A figure whose image has a width

<figure>
  <img src="sized.png" width="50%" />
  <figcaption>A sized figure.</figcaption>
</figure>

## An image alone on its line, with an alt and a width

<img src="logo.png" alt="A logo" width="40" />

## An image alone on its line, with an identifier, a class and a title

<img src="titled.jpg" id="img-titled" class="rounded" title="A title" alt="A titled image" />

## An image inside a paragraph, with a width

Text with an <img src="icon.png" alt="icon" width="16" /> inside it.
