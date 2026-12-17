# Images and figures written in HTML

## A figure with a caption and an alt

<figure>
  <img src="x.jpg" alt="alt" />
  <figcaption>A caption.</figcaption>
</figure>

## A figure with an alt equal to the caption

<figure>
  <img src="same.jpg" alt="Same text" />
  <figcaption>Same text</figcaption>
</figure>

## A figure with an alt and no caption

<figure>
  <img src="logo.png" alt="A logo" />
</figure>

## A figure with neither a caption nor an alt

<figure><img src="plain.png"></figure>

## A figure with a formatted caption in a paragraph

<figure>
  <img src="formatted.png" />
  <figcaption><p>A <em>formatted</em> caption with a <a href="https://example.com">link</a> &amp; an entity.</p></figcaption>
</figure>

## A figure with its caption above the image

<figure>
  <figcaption>Above the image.</figcaption>
  <img src="above.png" />
</figure>

## A figure in a list item

- An item

  <figure>
    <img src="item.png" />
    <figcaption>In a list item.</figcaption>
  </figure>

## An image alone on its line

<img src="alone.png" alt="An image alone" />

## An image alone on its line, without an alt

<img src="alone-without-alt.png">

## Images inside a paragraph

Text with an <img src="icon.png" alt="icon" /> inside it, and <img src="second.png"> another.

## Images in list items

- <img src="tight.png" alt="Alone in an item" />
- Text and an <img src="inline.png" alt="inline image" />

1. An item

   <img src="loose.png" alt="Alone in its paragraph" />

## An image in a block quote

> <img src="quoted.png" alt="Quoted" />
