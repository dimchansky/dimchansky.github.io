// On the home page and /tags/, on wide screens: lay the tag list out as a dense word cloud
// (d3-cloud), drawn as SVG links. The plain list stays for phones, for
// browsers without modules, and for anyone the script fails for.
import CloudLayout from "./d3-cloud.js";

var list = document.querySelector(".word-cloud");
var wide = window.matchMedia("(min-width: 48rem)");
var SVG = "http://www.w3.org/2000/svg";
var cloud = null;

// A small seeded generator, so the cloud comes out the same on every visit.
function seeded(seed) {
  return function () {
    seed = (seed + 0x6d2b79f5) | 0;
    var t = Math.imul(seed ^ (seed >>> 15), 1 | seed);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

function hash(s) {
  var h = 0;
  for (var i = 0; i < s.length; i++) h = (h * 31 + s.charCodeAt(i)) | 0;
  return Math.abs(h);
}

function build() {
  var width = list.parentNode.clientWidth;
  var height = Math.round(width * 0.62);
  var font = getComputedStyle(list).fontFamily;
  var words = Array.prototype.map.call(list.querySelectorAll("a"), function (a) {
    var w = parseFloat(a.style.getPropertyValue("--w")) || 0;
    // One- and two-letter tags ("c") get lost at the smallest size: give them
    // the size of a mid-weight word and keep them upright.
    var tiny = a.textContent.length <= 2;
    return {
      link: a,
      text: a.textContent,
      size: Math.round(17 + 55 * w) + (tiny ? 16 : 0),
      weight: Math.round((400 + 300 * w) / 100) * 100,
      // About a third of the smaller words stand upright.
      rotate: !tiny && w < 0.6 && hash(a.textContent) % 3 === 0 ? -90 : 0
    };
  }).sort(function (a, b) { return b.size - a.size; });

  // Shrink everything a little until every word fits in the box.
  for (var scale = 1; scale > 0.4; scale -= 0.06) {
    var layout = new CloudLayout().size([width, height]).overflow(false).random(seeded(7));
    var placed = [];
    for (var i = 0; i < words.length; i++) {
      var word = words[i];
      var sprite = layout.getSprite(word.text, {
        font: font, weight: word.weight, rotate: word.rotate,
        size: Math.max(12, word.size * scale), padding: 3, datum: word
      });
      var p = sprite && layout.place(sprite);
      if (!p) break;
      placed.push(p);
    }
    if (placed.length === words.length) return draw(layout, placed);
  }
  return null;
}

function draw(layout, placed) {
  var b = layout.bounds();
  var pad = 4;
  var svg = document.createElementNS(SVG, "svg");
  svg.setAttribute("class", "word-cloud-svg");
  svg.setAttribute("role", "list");
  svg.setAttribute("aria-label", "Облако меток");
  svg.setAttribute("viewBox", [b[0].x - pad, b[0].y - pad,
    b[1].x - b[0].x + 2 * pad, b[1].y - b[0].y + 2 * pad].join(" "));
  placed.forEach(function (p) {
    var src = p.datum.link;
    var a = document.createElementNS(SVG, "a");
    a.setAttribute("href", src.getAttribute("href"));
    a.setAttribute("class", src.className);
    a.setAttribute("role", "listitem");
    a.setAttribute("aria-label", src.getAttribute("aria-label"));
    var title = document.createElementNS(SVG, "title");
    title.textContent = src.getAttribute("title");
    var text = document.createElementNS(SVG, "text");
    text.setAttribute("text-anchor", "middle");
    text.setAttribute("font-size", p.size);
    text.setAttribute("font-weight", p.weight);
    text.setAttribute("transform", "translate(" + p.x + "," + p.y + ") rotate(" + p.rotate + ")");
    text.textContent = p.text;
    a.append(title, text);
    svg.append(a);
  });
  return svg;
}

function update() {
  if (wide.matches && !cloud) {
    cloud = build();
    if (!cloud) return;
    list.after(cloud);
    list.hidden = true;
  } else if (!wide.matches && cloud) {
    cloud.remove();
    cloud = null;
    list.hidden = false;
  }
}

if (list) {
  document.fonts.ready.then(function () {
    update();
    wide.addEventListener("change", update);
  });
}
