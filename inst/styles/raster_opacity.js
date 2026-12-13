// when a raster opacity slider moves, update the CSS variable on its map
$(document).on('input change', 'input[id$="-opacity"]', function () { // assumes the module's IDs are ns("opacity") and ns("map") - as in map_card_module
  const mapId = this.id.replace(/-opacity$/, '-map');
  const map = document.getElementById(mapId);
  if (map) {
    map.style.setProperty('--raster-opacity', this.value);
  }
});
