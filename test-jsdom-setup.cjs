const { JSDOM } = require("jsdom");

const dom = new JSDOM("", { url: "http://localhost/" });

global.window = dom.window;
global.document = dom.window.document;
global.navigator = dom.window.navigator;
global.Element = dom.window.Element;
global.getComputedStyle = dom.window.getComputedStyle;

global.jQuery = global.$ = require("jquery");
