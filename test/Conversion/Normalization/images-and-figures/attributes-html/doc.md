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

## A figure with an align attribute

<figure align="center">
  <img src="centered.png" />
  <figcaption>A centered figure.</figcaption>
</figure>

## A figure whose image has an hspace attribute

<figure>
  <img src="spaced.png" hspace="10" />
  <figcaption>A figure with a spaced image.</figcaption>
</figure>

## An image alone on its line, with an alt and a width

<img src="logo.png" alt="A logo" width="40" />

## An image alone on its line, with an identifier, a class and a title

<img src="titled.jpg" id="img-titled" class="rounded" title="A title" alt="A titled image" />

## An image inside a paragraph, with a width

Text with an <img src="icon.png" alt="icon" width="16" /> inside it.

## An image alone on its line, with an align attribute

<img src="aligned.png" align="right" />

## An image inside a paragraph, with an align attribute

Text with an <img src="aligned-icon.png" alt="icon" align="right" /> inside it.
