// Creates a host in parent with a shadow tree whose sheet is styleText, or which adopts the given sheets.
function createHost(parent, { styleText, adoptedStyleSheets } = { }) {
  const host = document.createElement('div');
  parent.append(host);
  const root = host.attachShadow({ mode: 'open' });
  if (styleText !== undefined)
    root.innerHTML = `<style>${styleText}</style>`;
  if (adoptedStyleSheets)
    root.adoptedStyleSheets = adoptedStyleSheets;
  const target = document.createElement('div');
  target.id = 't';
  root.append(target);
  return { host, root, target };
}

function sheetWith(text) {
  const sheet = new CSSStyleSheet();
  sheet.replaceSync(text);
  return sheet;
}

const green = 'rgb(0, 128, 0)';
const red = 'rgb(255, 0, 0)';
const blue = 'rgb(0, 0, 255)';
