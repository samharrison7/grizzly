#!/usr/bin/env python3
"""Generate the logos in docs/_static: grizzly-logo, grizzly-logo-dark, grizzly-icon and
grizzly-favicon.

Run from the repository root: python3 tools/generate_logo.py
"""
from pathlib import Path

# Shades of the bear, from light to dark, then two for the muzzle and ears
LIGHT_MODE = ["#9A78C0", "#7F59A6", "#6A478C", "#523672", "#BDA4D8", "#E6DAF2"]
DARK_MODE = ["#B397D3", "#9875BE", "#7F5BA6", "#694790", "#CFBBE4", "#F1E9F8"]
EITHER_MODE = ["#A586C9", "#8B67B2", "#734F96", "#5F4082", "#C6B0DE", "#EDE3F6"]
INK = "#1E1229"     # Eyes, nose and mouth

# The facets on the left of the face, which are mirrored for the right. Each has the index of its
# shade on the left, the same for the right, then its points
FACETS = [
    (3, 3, [(34, 42), (22, 62), (26, 90), (46, 104), (86, 62), (74, 42), (54, 34)]),    # Ear
    (5, 4, [(45, 53), (37, 67), (42, 84), (66, 63), (58, 52)]),                         # Inner ear
    (0, 1, [(128, 48), (84, 60), (102, 122), (128, 130)]),                              # Forehead
    (1, 2, [(84, 60), (40, 98), (28, 142), (102, 122)]),                                # Brow
    (2, 3, [(28, 142), (102, 122), (82, 170), (42, 196)]),                              # Cheek
    (3, 3, [(42, 196), (82, 170), (94, 231), (70, 221)]),                               # Jaw
    (4, 0, [(102, 122), (128, 130), (128, 170), (82, 170)]),                            # Bridge
    (5, 4, [(82, 170), (128, 170), (128, 239), (94, 231)]),                             # Muzzle
]
NOSE = "M104 170H152L149 186L135 198H121L107 186Z"
MOUTH = ("M125 196H131V212L146 209L153 203L157 207.5L149 215L128 219.5L107 215L99 207.5L103 203"
         "L110 209L125 212Z")
EYE = [(63, 129), (71, 127.5), (87, 132), (90, 136), (89, 145), (82, 152.5), (71, 152.5), (63, 145)]
# Not mirrored, as the light on both eyes comes from the same direction
GLINTS = ("M75 132.5L81 134L82.5 138.5L78 142L72.5 138.5Z"
          "M179 132.5L185 134L186.5 138.5L182 142L176.5 138.5Z")

# A simpler face for the favicon, as the full one isn't clear at 16 pixels
SMALL_FACETS = [
    (2, 3, [(34, 38), (18, 62), (24, 96), (46, 108), (92, 62), (76, 38), (54, 30)]),    # Ear
    (0, 1, [(128, 46), (84, 58), (28, 104), (20, 146), (128, 146)]),                    # Forehead
    (1, 2, [(20, 146), (128, 146), (128, 238), (88, 238), (60, 222), (36, 196)]),       # Cheek
    (5, 4, [(90, 130), (128, 130), (128, 244), (88, 238), (66, 176)]),                  # Muzzle
]
SMALL_NOSE = "M100 160H156L151 178L138 191H118L105 178Z"
SMALL_EYE = [(52, 117), (62, 114), (83, 120), (88, 126), (87, 137), (78, 146), (62, 146), (52, 136)]

# "Grizzly" in Space Grotesk Bold (SIL Open Font License), as outlines so that no font is needed
WORDMARK = (
    "M317.3 194.2Q305.8 194.2 296.4 189Q287 183.8 281.5 173.8Q276 163.8 276 149.4V122.6"
    "Q276 101 288.2 89.4Q300.3 77.8 321.1 77.8Q341.8 77.8 353 88.7Q364.3 99.7 364.3 118.4V119"
    "H343.5V117.8Q343.5 111.8 341 107Q338.6 102.2 333.6 99.4Q328.6 96.6 321.1 96.6"
    "Q309.9 96.6 303.5 103.5Q297.1 110.4 297.1 122.2V149.8Q297.1 161.4 303.5 168.6"
    "Q309.9 175.7 321.4 175.7Q333 175.7 338.2 169.6Q343.5 163.5 343.5 154.2V152.6H317V134.7"
    "H364.3V192H344.8V181.3H341.9Q340.8 184 338.3 187Q335.8 190.1 330.9 192.2"
    "Q325.9 194.2 317.3 194.2ZM384.1 192V112.6H404V121.6H406.8Q408.6 116.8 412.7 114.6"
    "Q416.8 112.3 422.2 112.3H431.8V130.2H421.9Q414.2 130.2 409.2 134.3"
    "Q404.3 138.4 404.3 146.9V192ZM446.5 192V112.6H466.6V192ZM456.6 103.4"
    "Q451.1 103.4 447.4 99.8Q443.6 96.3 443.6 90.6Q443.6 84.8 447.4 81.3"
    "Q451.1 77.8 456.6 77.8Q462.2 77.8 465.8 81.3Q469.5 84.8 469.5 90.6Q469.5 96.3 465.8 99.8"
    "Q462.2 103.4 456.6 103.4ZM485.2 192V168L528.7 131.8V129.3H486.8V112.6H550.8V136.6"
    "L507.2 172.8V175.4H552V192ZM567 192V168L610.6 131.8V129.3H568.6V112.6H632.6V136.6"
    "L589.1 172.8V175.4H633.9V192ZM651.8 192V80H672V192ZM702 224V206.4H745.2"
    "Q749.7 206.4 749.7 201.6V181.6H746.8Q745.5 184.3 742.8 187Q740.1 189.8 735.4 191.5"
    "Q730.8 193.3 723.6 193.3Q714.3 193.3 707.4 189Q700.4 184.8 696.6 177.3"
    "Q692.7 169.8 692.7 160V112.6H712.9V158.4Q712.9 167.4 717.3 171.8Q721.7 176.3 729.8 176.3"
    "Q739.1 176.3 744.2 170.2Q749.4 164 749.4 153V112.6H769.5V206.1Q769.5 214.2 764.7 219.1"
    "Q759.9 224 751.9 224Z"
)


def mirror(points):
    """Reflect points in the middle of the face, x = 128"""
    return [(256 - x, y) for x, y in points]


def pair(points):
    """Path of a shape and its mirror image"""
    return "".join("M" + "L".join(f"{x} {y}" for x, y in side) + "Z"
                   for side in (points, mirror(points)))


def bear(shades, facets, features, glints=""):
    polygons = ""
    for left, right, points in facets:
        for shade, side in ((left, points), (right, mirror(points))):
            corners = " ".join(f"{x},{y}" for x, y in side)
            polygons += f'<polygon points="{corners}" fill="{shades[shade]}" stroke="{shades[shade]}"/>'
    # The thin strokes hide hairline gaps between the facets
    face = f'<g stroke-width="1" stroke-linejoin="round">{polygons}</g><path d="{features}" fill="{INK}"/>'
    return face + (f'<path d="{glints}" fill="#fff"/>' if glints else "")


def write_svg(name, view_box, content):
    Path(f"docs/_static/{name}.svg").write_text(
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="{view_box}" role="img" aria-label="Grizzly">'
        f"<title>Grizzly</title>{content}</svg>\n")


features = NOSE + MOUTH + pair(EYE)
for name, shades, text in (("grizzly-logo", LIGHT_MODE, "#3B2653"),
                           ("grizzly-logo-dark", DARK_MODE, "#EFE7F8")):
    write_svg(name, "8 20 783 232", bear(shades, FACETS, features, GLINTS)
              + f'<path d="{WORDMARK}" fill="{text}"/>')
write_svg("grizzly-icon", "8 16 240 240", bear(EITHER_MODE, FACETS, features, GLINTS))
write_svg("grizzly-favicon", "8 17 240 240",
          bear(EITHER_MODE, SMALL_FACETS, SMALL_NOSE + pair(SMALL_EYE)))
