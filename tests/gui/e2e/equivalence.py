"""Exact DOM and bounded pixel comparisons for archived GUI states."""

from PIL import Image, ImageChops


def visual_difference(left, right, diff_path):
    with Image.open(left) as source:
        a = source.convert("RGB")
    with Image.open(right) as source:
        b = source.convert("RGB")
    if a.size != b.size:
        return {"status": "different_dimensions", "sizes": [a.size, b.size]}
    diff = ImageChops.difference(a, b)
    box = diff.getbbox()
    if box is None:
        return {"status": "pixel_identical", "size": a.size, "changed_pixels": 0}
    red, green, blue = diff.split()
    maximum = ImageChops.lighter(red, ImageChops.lighter(green, blue))
    histogram = maximum.histogram()
    strong = sum(histogram[3:])
    amplified = diff.point(lambda value: min(255, value * 4))
    amplified.save(diff_path)
    return {
        "status": "pixel_difference_for_review" if strong else "low_amplitude_only",
        "size": a.size, "changed_pixels": sum(histogram[1:]), "pixels_delta_over_2": strong,
        "max_channel_delta": max(value for value, count in enumerate(histogram) if count),
        "box": box, "diff": diff_path.name,
    }
