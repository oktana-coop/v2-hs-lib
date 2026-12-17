# Complex figures

## Two images sharing a caption

<figure>
  <img src="a.jpg" alt="a" /> <img src="b.jpg" alt="b" />
  <figcaption>Shared caption.</figcaption>
</figure>

## A caption of two paragraphs

<figure>
  <img src="x.jpg" />
  <figcaption><p>One.</p><p>Two.</p></figcaption>
</figure>

## Two captions

<figure>
  <figcaption>Above.</figcaption>
  <img src="x.jpg" />
  <figcaption>Below.</figcaption>
</figure>

## An image in a paragraph

<figure>
  <p><img src="x.jpg" /></p>
  <figcaption>A caption.</figcaption>
</figure>

## A linked image

<figure>
  <a href="https://example.com"><img src="x.jpg" /></a>
  <figcaption>A caption.</figcaption>
</figure>

## Text next to the image

<figure>
  <img src="x.jpg" /> Some text.
</figure>

## A picture

<figure>
  <picture>
    <source srcset="x.webp" type="image/webp" />
    <img src="x.jpg" />
  </picture>
  <figcaption>A caption.</figcaption>
</figure>

## A video

<figure>
  <video src="clip.mp4" controls></video>
  <figcaption>A caption.</figcaption>
</figure>

## A comment

<figure>
  <!-- A note -->
  <img src="x.jpg" />
</figure>

## No image

<figure>
  <blockquote>A quote.</blockquote>
  <figcaption>A caption.</figcaption>
</figure>
