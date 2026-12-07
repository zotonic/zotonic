---
keywords:
  - reference
  - frontend_developer
  - template
  - image_management
  - media_resource
  - render
---

::: aside
See also

- [Media](/id/doc_developerguide_media#guide-media) developer guide.
- [Media classes](/id/doc_developerguide_media#guide-media-classes) for options that are only available in mediaclass files.
- `tag#image_url`, `tag#image_data_url` and `tag#media` tags.
:::

Show a still image using an `<img\>` element. The image will be automatically resized to the desired size and filters. For video, use the `tag#media` tag instead.

For example:


```django
{% image "cow.jpg" width=200 height=200 crop %}
```

This will generate an image tag for the image “cow.jpg” (in the files/archive directory) of 200x200 pixels. The image will be resized and cropped to the requested size. The image tag will be something like (the checksum will vary per sign key):


```html
<img src="/image/cow.jpg%28200x200%29%28crop%29%28981E1AD8DA60381D00C094F0EE1311F5%29.jpg" width="200" height="200" />
```

The file argument can be one of the following:

*   filename relative to the archive folder (“cow.jpg” is always present)
*   resource id of a resource with attached file (mostly of the category “media”)
*   property list of a resource’s medium record.

So, to render a resource’s depiction:


```django
{% image id width=200 height=200 %}
```

::: note
Even without arguments, the image is processed and scaled according to the [quality](#image-quality) argument’s default value.
:::



Low-quality placeholders
------------------------

Use `placeholder` to show a tiny inline background while the image loads:

```django
{% image id mediaclass="thumbnail" placeholder loading="lazy" style="border-radius: 4px;" %}
```

A single GIF, at most 8 pixels on its longest side and 8 colors, is generated
asynchronously for each medium after upload or extracted-preview changes. It is
stored in the medium properties. Rendering never waits for conversion or queues
work; missing placeholders simply render as ordinary images. Transparency is
preserved using GIF's single transparent palette entry (included in the eight-color
limit). After resizing, alpha is thresholded at 50%; GIF cannot retain partial
opacity. The background remains behind the loaded image, so differently cropped
or partially transparent images can reveal it.

The placeholder represents the source, with orientation corrected. Crops,
rotations and filters in individual image tags or mediaclasses are approximated,
not reproduced. For responsive images the same placeholder is used for all sizes.

The generated background image is merged into the existing `style` attribute,
before caller declarations so that caller styles take precedence. Existing classes
are preserved. The feature needs no JavaScript and does not change `src`, `srcset`
or native lazy loading. CSP must allow inline style attributes and `data:` image
sources.

### Representative color

The same asynchronous job stores `placeholder_color` in the medium properties.
It is an uppercase `#RRGGBB` string containing the arithmetic average of the
8-pixel placeholder's visible RGB pixels after quantization. Transparent pixels
are excluded; fully transparent placeholders have no replacement color. This is
an approximation of the source's average color, not its dominant color, and does
not account for individual mediaclass crops.

Read the value as `m.media[id].placeholder_color` in templates or from the map
returned by `m_media:get(Id, Context)` in Erlang. It can be absent while generation
is pending or for older placeholders; run the backfill below to populate it.
When using stored values, verify that `placeholder_source` still matches the
medium's `preview_filename`, or its image `filename` when there is no preview.
Use normal resource visibility checks and validate imported values before
inserting them into CSS.

Use the `placeholder_color` image-tag option to display a solid background:

```django
{% image id placeholder_color loading="lazy" style="border-radius: 4px;" %}
```

This prepends `background-color:#RRGGBB;` to the existing `style` attribute.
Caller declarations come last, so an explicit `background-color` or `background`
style takes precedence. The tag checks resource visibility, source identity and
hex color syntax. Missing, stale or invalid colors add no style. This option
needs no JavaScript or placeholder stylesheet; CSP must permit inline styles.

`placeholder` continues to use the GIF. Both options can be combined to put the
GIF over the solid color. A solid color remains behind the loaded image and fills
its transparent areas, so use `placeholder_color` only when that is intended.
Neither option changes image URLs, `srcset` or native lazy loading. Set
`placeholder_color=false` to disable the color background.

Color extraction shares the GIF conversion, storage, source checks and cache
invalidation; it requires no additional image conversion.

### Include the placeholder stylesheet

The standard `base.tpl`, `base_simple.tpl` and `admin_base.tpl` already include
`css/z.image-placeholder.css` in their CSS bundles. The `_html_head.tpl` and
`_html_head_admin.tpl` module includes do **not** load it.

If your site overrides the base template, add `css/z.image-placeholder.css` to its
existing `{% lib %}` CSS list inside `<head>`, preferably before your site's own
styles so they can override the defaults:

```django
{% lib
    "css/z.image-placeholder.css"
    "css/site.css"
%}
```

The stylesheet gives `img.z-image-placeholder` a centered, non-repeating background
with `background-size: cover`. The image tag adds this class and the image-specific
inline background only when a stored placeholder is available. The stylesheet is
required for the intended sizing and positioning; the inline data URL alone does
not supply these defaults.

When declaring the stylesheet from a shared partial, you can collect it instead:

```django
{% lib "css/z.image-placeholder.css" collect %}
```

A later ordinary CSS `{% lib %}` tag emits the collected stylesheet before its own
files. If there is no later CSS include, place `{% lib flush="css" %}` before
`</head>`. A JavaScript-only lib tag does not flush CSS; do not rely on the body’s
`{% script %}` tag or the end-of-page fallback to load head styles.

For existing media, administrators can queue a resumable backfill from Erlang:

```erlang
z_media_placeholder:backfill(Context).
```

This requires `use.mod_admin_config`. Rerunning the backfill also regenerates
placeholders from older generator versions, including previously skipped
transparent images. Replacement jobs verify the source before
saving; medium deletion removes the stored placeholder with the medium. Generated
preview cleanup does not remove these source placeholders.

Arguments
---------



### width

The maximum with of the image. Example:


```django
width=200
```



### height

The maximum height of the image. Example:


```django
height=200
```



### nowh

Do not generate the width and height attributes. Per default the image width and height are calculated and added to the generated `img` tag. This option prevents the addition of width and height attributes.



### mediaclass

The [media class](/id/doc_developerguide_media#guide-media-classes) of the image. Example:


```django
mediaclass="thumb"
```

The mediaclass is added as a CSS class to the generated image, prefixed with `mediaclass-`. For example:


```django
{% img mediaclass="large" %}
```

Might become:


```django
<img src="/image/2021/3/29/pic.jpg%28mediaclass-large.e911845ed2e692bab8ebceb676409a04066cf43b%29.jpg"
     decoding="async" alt="" class="mediaclass-large" width="2459" height="800">
```



### background

The background color for transparent image parts, specified as ImageMagick colors. Example:


```django
background="white"
```



### removebg

Removes the image background. Accepts an optional fuzziness parameter (from 0 to 100). Examples:


```django
removebg
removebg=50
```

Optionally a background color can be given as well:

removebg=”black,50”



### blur

Blur the image, making it less sharp. See ImageMagick blur for valid argument values. Example:


```django
blur="20x8"
```



### rotate3d

Rotate the image in three dimensions: roll, tilt and pan. The size of the original image and canvas is maintained. This results in clipping at the edges.

rotate3d is useful for straigthening photos of flag objects that are taken under an angle.

The rotate3d accepts three arguments:


```django
rotate3d=[ 1, 2, -3 ]
```

This rotates the image:

*   Roll 1 degree clockwise around the Z axis (like css rotateZ).
*   Tilt 2 degrees clockwise around the X axis (like css rotateX)
*   Pan 3 degrees counter clockwise around the Y axis (like css rotateY)

The center of the rotation is at the center of the image.

rotate3d, rotate and cropp are applied before other operations.



### rotate

Rotate the image by a multiple of 90 degrees. The image size is adjusted according to the rotation:


```django
rotate=90
```

This will rotate the image 90 degrees clockwise. Use a negative number to rotate counter clockwise.

Acceptable values are: `0`, `90`, `180`, `270`, `-90`, `-180`, and `-270`

rotate3d, rotate and cropp are applied before other operations.



### cropp

Crop percentages from the sides of an image. The image is cropped by a percentage of the width and/or height. The crop’s argument is a list of numbers, in the order: left, right, top, bottom:


```django
cropp=[ 10, 15, 20, 30 ]
```

The example above crops 10% from the left side, 15% from the right, 20% from the top, and 30% from the bottom. The resulting image will be 65% of the original width and 50% of the original height.

rotate3d, rotate and cropp are applied before other operations.



### crop

Crop the image. The resulting image will have the exact width and height as described in the `width` and `height` arguments (see above).

The `crop` argument determines the cropping center. It either has the form `+x+y` (a set of coordinates in the image) or one of `north`, `north_east`, `east`, `south_east`, `south`, `south_west`, `west`, `north_west` and `center` (the default). To define the cropping in your template:


```django
crop="south"
crop="+100+100"
crop=[100, 100]
```

The cropping center can also be determined by editors on the media item’s admin page (using `module#mod_image_edit`). Without any argument, the image will be cropped around the user-defined cropping center:


```django
crop
```

The coordinate of the cropping center is relative to the original image, before rotate and cropp operations.

If `module#mod_media_exif` and `module#mod_image_edit` are enabled then the focal point information of the image is taken as the cropping center for automatic cropping.



### extent

Add whitespace around the image until it fits the requested dimensions. Resize the image so that it fits inside the width/height box, then extend the image with a white background.



### upscale

Forces the image to scale up to the requested dimensions.



### flip

Mirror left and right sides of the image.



### flop

Mirror the top and bottom of the image.



### grey

Make the image greyscale.



### brightness

Change the brightness of an image. A percentage in the range of -100 .. 100(%). Negative values darken the image, positive brighten the image. This applies a lineair multiplier to the input image, similar to the css brighten filter. Defaults to 0, no change.



### contrast

Change the contrast of an image. A percentage in the range of -100 .. 100(%). Negative values decrease the contrast of the image, positive values increase the contrast. A value of -100 results in a gray image. Defaults to 0, no change.



### lossless

Controls whether resized image should become JPEG (`lossless=false`) or PNG/GIF images (`lossless=true`). When set to `auto`, PNG and GIF images will stay PNG/GIF images after resizing.

This protects PNG/GIF clip art and logos from being encoded as JPEGs and becoming blurry.

Defaults to `false`. Examples:


```django
lossless=true
lossless=`auto`
lossless=false
```



### interlace

Make a progressive JPEG or interlaced PNG/GIF image.

Use `line` or `plane` to create an interlaced PNG or GIF or progressive JPEG image.

`line` uses scanline interlacing (RRR...GGG...BBB...RRR...GGG...BBB...), and `plane` uses plane interlacing (RRRRRR...GGGGGG...BBBBBB...).

For JPEG images this is per default set to `plane`. To disable set to `none`.

Example:


```django
interlace=plane
```



### mono

Make the image black and white.



### quality

Set the quality of the resulting JPEG. An integer between 0 and 100, where 100 is best quality. The default quality is inversely proportional to the output image resolution: higher-resolution images still look good even with a limited quality.

::: note
Images smaller than 400x400 are sharpened before JPEG compression.
:::

Example:


```django
quality=70
```



### link

Add a `<a\>` tag around the generated `<img\>` tag. The destination depends on the value given.

Possible values:

*   none; links to the image page itself
*   an integer: to the page with that id
*   any other value: assumed to be a URL.



### alt

The text for the `alt="..."` attribute of the `<img\>`. Example:


```django
alt="A nice image"
```



### class

The text for the `class="..."` attribute of the `<img\>`. Example:


```django
class="figure"
```



### format

Use `webp` to produce an image in WebP format. This reduces the image size by approximately 30%. With `lossless` set to `auto`, it uses lossless compression when the input image is a GIF or PNG.

::: note
`webp` is currently the only possible option.
:::

Example:


```django
format=`webp`
```



### absolute\_url

Ensure that the generated URL contains the `tag#url`.
