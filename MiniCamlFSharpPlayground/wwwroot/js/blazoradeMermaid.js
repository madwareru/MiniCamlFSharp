// ponytail: overrides Blazorade's CDN loader; remove when the package supports configurable module URLs.
import mermaid from "./mermaid.bundle.js";

export async function run(id, definition, configuration) {
    const elem = document.getElementById(id);
    if (!elem) {
        console.warn("Mermaid: no element with id:", id);
        return;
    }

    elem.removeAttribute("data-processed");
    elem.innerHTML = definition;
    await renderOnly(elem, configuration);
}

let renderCount = 0;

export async function renderOnly(target, configuration) {
    if (renderCount === 0) {
        renderCount = 1;
        await prerenderDiagram();
    }

    if (configuration) {
        mermaid.initialize(configuration);
    }

    let nodes;
    if (typeof target === "string") {
        nodes = Array.from(document.querySelectorAll(target));
    } else if (target instanceof Element) {
        nodes = [target];
    } else {
        nodes = [];
    }

    if (nodes.length === 0) return;
    await mermaid.run({ nodes });
    renderCount++;
}

async function prerenderDiagram() {
    const body = document.body;
    if (!body) return;

    const dt = new Date();
    const id = `blzrd-${dt.getFullYear()}${dt.getMonth()}${dt.getDate()}${dt.getHours()}${dt.getMinutes()}${dt.getSeconds()}${dt.getMilliseconds()}`;
    const diagElement = document.createElement("pre");
    diagElement.id = id;
    body.appendChild(diagElement);
    await run(id, "flowchart TB\na-->b");
    diagElement.remove();
}
