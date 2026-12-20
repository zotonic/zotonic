(function () {
  const THEME_DEFAULT_COLORS = {
    light: {
      nodeDefault: "#0f4c5c",
      edgeDefault: "#6b6b6b",
      label: "#1b1b1b",
      outlinedLabel: "#1b1b1b",
      hoverLabelBg: "#fff8ef",
      edgeIncoming: "#2a9d8f",
      edgeOutgoing: "#e4572e",
      edgePath: "#4c6ef5",
      edgeHoverPath: "#7c3aed",
      nodeActive: "#e4572e",
      nodeStartOutline: "#1b1b1b",
      dimNode: "#c7c3bb",
      dimEdge: "#d1ccc4",
      muted: "#7a7368"
    },
    dark: {
      nodeDefault: "#7dd3e6",
      edgeDefault: "#8b97a6",
      label: "#f3efe9",
      outlinedLabel: "#f3efe9",
      hoverLabelBg: "#18202a",
      edgeIncoming: "#5ad1be",
      edgeOutgoing: "#ff8f70",
      edgePath: "#89a8ff",
      edgeHoverPath: "#b68cff",
      nodeActive: "#ff8f70",
      nodeStartOutline: "#f3efe9",
      dimNode: "#44505f",
      dimEdge: "#3f4956",
      muted: "#a8b1bd"
    }
  };

  const THEME_CATEGORY_STYLES = {
    article: {
      size: 8,
      light: "#355c7d",
      dark: "#8fb0d8"
    },
    person: {
      size: 9,
      light: "#6c5b7b",
      dark: "#b7a1d1"
    },
    keyword: {
      size: 7,
      light: "#c06c84",
      dark: "#f09ab1"
    },
    collection: {
      size: 9,
      light: "#2a9d8f",
      dark: "#64d6c7"
    },
    image: {
      size: 8,
      light: "#f4a261",
      dark: "#ffc78f"
    },
    video: {
      size: 8,
      light: "#e76f51",
      dark: "#ff9c85"
    }
  };

  let themeObserver = null;

  // Read the active Bootstrap theme from the root element.
  function getThemeName() {
    return document.documentElement.getAttribute("data-bs-theme") === "dark" ? "dark" : "light";
  }

  // Read a CSS variable with a fallback for theming.
  function readCssColor(varName, fallback) {
    const value = getComputedStyle(document.documentElement).getPropertyValue(varName).trim();
    return value || fallback;
  }

  // Resolve the runtime color palette from CSS variables.
  function resolveColors() {
    const theme = getThemeName();
    const fallback = THEME_DEFAULT_COLORS[theme];
    return {
      nodeDefault: readCssColor("--graph-node", fallback.nodeDefault),
      edgeDefault: readCssColor("--graph-edge", fallback.edgeDefault),
      label: readCssColor("--graph-label", fallback.label),
      outlinedLabel: readCssColor("--graph-label-outlined", fallback.outlinedLabel),
      hoverLabelBg: readCssColor("--graph-label-hover-bg", fallback.hoverLabelBg),
      edgeIncoming: readCssColor("--graph-edge-incoming", fallback.edgeIncoming),
      edgeOutgoing: readCssColor("--graph-edge-outgoing", fallback.edgeOutgoing),
      edgePath: readCssColor("--graph-edge-path", fallback.edgePath),
      edgeHoverPath: readCssColor("--graph-edge-hover-path", fallback.edgeHoverPath),
      nodeActive: readCssColor("--graph-node-active", fallback.nodeActive),
      nodeStartOutline: readCssColor("--graph-node-outline", fallback.nodeStartOutline),
      dimNode: readCssColor("--graph-dim-node", fallback.dimNode),
      dimEdge: readCssColor("--graph-dim-edge", fallback.dimEdge),
      muted: readCssColor("--graph-muted", fallback.muted)
    };
  }

  // Resolve the default category color for the current theme.
  function resolveCategoryColor(category) {
    if (!category) return null;
    const key = String(category).toLowerCase();
    const style = THEME_CATEGORY_STYLES[key];
    if (!style) return null;
    const theme = getThemeName();
    return readCssColor(`--graph-category-${key}`, style[theme]);
  }

  let COLORS = resolveColors();
  const Graphology = window.graphology || {};
  const GraphCtor =
    Graphology.Graph || Graphology.default || window.Graph || window.graphology;
  const SigmaCtor =
    window.Sigma ||
    (window.sigma && (window.sigma.Sigma || window.sigma.default)) ||
    window.sigma;

  if (!GraphCtor || !SigmaCtor) {
    throw new Error("Sigma.js or Graphology failed to load.");
  }

  const container = document.getElementById("graph");
  const detailMeta = document.getElementById("selected-meta");
  const detailBody = document.getElementById("selected-detail");
  const resetButton = document.getElementById("reset-graph");
  const stepBackButton = document.getElementById("step-back");
  const relayoutButton = document.getElementById("re-layout");
  const zoomInButton = document.getElementById("zoom-in");
  const zoomOutButton = document.getElementById("zoom-out");
  const togglePathOnlyButton = document.getElementById("toggle-path-only");

  let graph = createGraph();
  let sigma = null;
  let activeNodeId = null;
  let hoverNodeId = null;
  let hoverEdgeId = null;
  const denseEdgeLimit = 50;
  const hoverDegreeLimit = 12;
  let startNodeId = null;
  const focusNodes = new Set();
  const focusEdges = new Set();
  let pathOnlyMode = false;
  let showActiveNeighborsInPathOnly = true;
  let showActiveConnectionsInNormal = true;
  const pathWeights = { outgoing: 1, incoming: 10 };
  let allowHiddenFilteredPaths = true;
  let activePathCache = { edges: [], nodes: [] };
  let suppressInitialFocus = false;
  let edgeCounter = 0;
  let edgesLoadingTimeoutMs = 15000;
  const edgesLoadingTimers = new Map();
  let layoutFrame = null;
  let layoutRunning = false;
  let layoutWorker = null;
  let defaultUseWorker = false;
  let dragNodeId = null;
  let dragStart = null;
  let dragActive = false;
  let dragTarget = null;
  const dragHoldMs = 2000;
  const dragReleaseMs = 2000;
  const releaseTimes = new Map();
  const layoutSettings = {
    iterations: 300,
    stepsPerFrame: 5,
    gravity: 1,
    scalingRatio: 10,
    slowDown: 1,
    strongGravityMode: false,
    attractScale: 0.004,
    repelScale: 0.009,
    gravityScale: 0.006,
    edgeAttractionWeight: 3
  };
  const layoutGuard = {
    maxDegreeSoftLimit: 200,
    maxNodesSoftLimit: 600
  };
  const batchSettings = {
    nodesPerBatch: 50,
    edgesPerBatch: 100
  };
  const pendingEdgeHints = new Map();
  let batchQueue = null;
  const batchHistory = [];
  let undoView = null;
  let baseGraphSaved = false;
  const resourceCategoryVisibility = new Map();
  const predicateVisibility = new Map();

  // Create the directed Graphology instance for Sigma.
  function createGraph() {
    return new GraphCtor({ type: "directed", multi: true, allowSelfLoops: true });
  }

  // Instantiate Sigma and wire graph interaction handlers.
  function ensureSigma() {
    if (sigma) {
      sigma.kill();
    }

    const drawHoverLabel = (context, data, settings) => {
      const label = data.fullLabel || data.label;
      if (!label) return;

      const fontSize = typeof settings.labelSize === "number" ? settings.labelSize : 14;
      const fontFamily = settings.labelFont || "Source Serif 4, Palatino, Georgia, serif";
      const paddingX = 10;
      const paddingY = 7;
      const radius = 6;
      const textX = data.x + data.size + 6;
      const textY = data.y;

      context.save();
      context.font = `${fontSize}px ${fontFamily}`;
      const textWidth = context.measureText(label).width;
      const boxX = textX - paddingX;
      const boxWidth = textWidth + paddingX * 2;
      const boxHeight = fontSize + paddingY * 2;
      const boxY = textY - boxHeight / 2;

      context.shadowColor = "rgba(0, 0, 0, 0.18)";
      context.shadowBlur = 12;
      context.shadowOffsetX = 0;
      context.shadowOffsetY = 3;
      context.fillStyle = COLORS.hoverLabelBg;
      context.beginPath();
      context.moveTo(boxX + radius, boxY);
      context.lineTo(boxX + boxWidth - radius, boxY);
      context.quadraticCurveTo(boxX + boxWidth, boxY, boxX + boxWidth, boxY + radius);
      context.lineTo(boxX + boxWidth, boxY + boxHeight - radius);
      context.quadraticCurveTo(boxX + boxWidth, boxY + boxHeight, boxX + boxWidth - radius, boxY + boxHeight);
      context.lineTo(boxX + radius, boxY + boxHeight);
      context.quadraticCurveTo(boxX, boxY + boxHeight, boxX, boxY + boxHeight - radius);
      context.lineTo(boxX, boxY + radius);
      context.quadraticCurveTo(boxX, boxY, boxX + radius, boxY);
      context.closePath();
      context.fill();
      context.shadowColor = "transparent";

      const outlineSize = data.size + (data.borderSize || 2);
      context.fillStyle = data.borderColor || COLORS.nodeStartOutline;
      context.beginPath();
      context.arc(data.x, data.y, outlineSize, 0, Math.PI * 2);
      context.closePath();
      context.fill();

      context.fillStyle = data.color || COLORS.nodeDefault;
      context.beginPath();
      context.arc(data.x, data.y, data.size, 0, Math.PI * 2);
      context.closePath();
      context.fill();

      context.fillStyle = COLORS.label;
      context.textBaseline = "middle";
      context.fillText(label, textX, textY);
      context.restore();
    };

    sigma = new SigmaCtor(graph, container, {
      defaultNodeColor: COLORS.nodeDefault,
      defaultEdgeColor: COLORS.edgeDefault,
      defaultEdgeType: "arrow",
      renderEdgeLabels: true,
      enableEdgeEvents: true,
      defaultDrawNodeHover: drawHoverLabel,
      hoverRenderer: drawHoverLabel,
      labelFont: "Source Serif 4, Palatino, Georgia, serif",
      labelSize: 14,
      defaultLabelColor: COLORS.label,
      labelColor: { color: COLORS.label },
      edgeLabelSize: 12,
      edgeLabelColor: { color: COLORS.muted },
      nodeReducer: (node, data) => {
        if (data.hidden) return { ...data, hidden: true };
        const isActive = node === activeNodeId;
        const isHover = node === hoverNodeId;
        const isStart = node === startNodeId;
        const inFocus = focusNodes.size === 0 || focusNodes.has(node);
        if (data.hidden || (pathOnlyMode && !inFocus)) {
          return { ...data, hidden: true };
        }
        if (!inFocus) {
          return {
            ...data,
            color: COLORS.dimNode,
            label: data.label,
            borderColor: data.borderColor,
            borderSize: data.borderSize
          };
        }
        if (!isActive && !isHover && !isStart) return data;
        const showOutline = isHover || isStart;
        return {
          ...data,
          color: isActive ? COLORS.nodeActive : data.color,
          size: isActive ? data.size + 2 : data.size,
          borderColor: showOutline ? COLORS.nodeStartOutline : data.borderColor,
          borderSize: showOutline ? 2 : data.borderSize,
          label: isHover ? data.fullLabel || data.label : data.label,
          labelColor: COLORS.label
        };
      },
      edgeReducer: (edge, data) => {
        const inFocus = focusEdges.size === 0 || focusEdges.has(edge);
        if (data.hidden || (pathOnlyMode && !inFocus)) {
          return { ...data, hidden: true };
        }
        // A hovered hub can have hundreds of identical labels. In that case
        // show only the individual edge under the pointer.
        if (graph.size > denseEdgeLimit) {
          const show = edge === hoverEdgeId || (hoverNodeId && graph.hasNode(hoverNodeId) && graph.degree(hoverNodeId) <= hoverDegreeLimit
            && graph.hasExtremity(edge, hoverNodeId));
          data = { ...data, label: show ? data.label : null, forceLabel: Boolean(show) };
        }
        if (!inFocus) {
          return { ...data, color: COLORS.dimEdge, size: Math.max(1, (data.size || 1) - 0.3) };
        }
        if (!activeNodeId) return data;
        const source = graph.source(edge);
        const target = graph.target(edge);
        const isPathEdge = graph.getEdgeAttribute(edge, "pathActive");
        const isHoverPathEdge = graph.getEdgeAttribute(edge, "pathHover");
        if (source === activeNodeId && target === activeNodeId) {
          return { ...data, color: COLORS.edgeOutgoing, size: Math.max(2, data.size || 1) + 1 };
        }
        if (source === activeNodeId) {
          return { ...data, color: COLORS.edgeOutgoing, size: Math.max(2, data.size || 1) + 1 };
        }
        if (target === activeNodeId) {
          return { ...data, color: COLORS.edgeIncoming, size: Math.max(2, data.size || 1) + 1 };
        }
        if (isPathEdge) {
          return { ...data, color: COLORS.edgePath, size: Math.max(2, data.size || 1) + 1 };
        }
        if (isHoverPathEdge) {
          return { ...data, color: COLORS.edgeHoverPath, size: Math.max(2, data.size || 1) + 1 };
        }
        return { ...data, color: data.color || "#6b6b6b", size: data.size || 1 };
      }
    });

    sigma.on("clickNode", ({ node }) => {
      if (!pathOnlyMode && activeNodeId === node) {
        showActiveConnectionsInNormal = !showActiveConnectionsInNormal;
        if (hoverNodeId === node) {
          hoverNodeId = null;
        }
      }

      if (pathOnlyMode && activeNodeId === node) {
        showActiveNeighborsInPathOnly = !showActiveNeighborsInPathOnly;
      } else {
        showActiveNeighborsInPathOnly = true;
        if (activeNodeId !== node) {
          showActiveConnectionsInNormal = true;
        }
      }
      activeNodeId = node;
      updateDetailPanel(node);
      updatePathHighlight();
      updateHoverPathHighlight();
      updateFocusSets();
      sigma.refresh();
      dispatchActiveResourceChange(node);
      dispatchResourceClick(node);
      if (
        !graph.getNodeAttribute(node, "edgesLoaded") &&
        !graph.getNodeAttribute(node, "edgesLoading")
      ) {
        graph.setNodeAttribute(node, "edgesLoading", true);
        scheduleEdgesLoadingTimeout(node);
        dispatchNeedsEdges(node);
      }
    });

    sigma.on("clickStage", () => {
      if (!activeNodeId) return;
      if (pathOnlyMode) {
        showActiveNeighborsInPathOnly = !showActiveNeighborsInPathOnly;
      } else {
        showActiveConnectionsInNormal = !showActiveConnectionsInNormal;
      }
      if (hoverNodeId === activeNodeId) {
        hoverNodeId = null;
      }
      updatePathHighlight();
      updateHoverPathHighlight();
      updateFocusSets();
      sigma.refresh();
    });

    sigma.on("enterEdge", ({ edge }) => {
      hoverEdgeId = edge;
      if (graph.size > denseEdgeLimit) sigma.refresh();
    });
    sigma.on("leaveEdge", () => {
      hoverEdgeId = null;
      if (graph.size > denseEdgeLimit) sigma.refresh();
    });

    sigma.on("enterNode", ({ node }) => {
      hoverNodeId = node;
      updatePathHighlight();
      updateHoverPathHighlight();
      updateFocusSets();
      sigma.refresh();
    });

    sigma.on("leaveNode", () => {
      hoverNodeId = null;
      updatePathHighlight();
      clearHoverPathHighlight();
      updateFocusSets();
      sigma.refresh();
    });

    sigma.on("downNode", ({ node, event }) => {
      dragNodeId = node;
      const raw = event.original || event;
      const rect = container.getBoundingClientRect();
      dragStart = {
        x: raw.clientX ?? rect.left + event.x,
        y: raw.clientY ?? rect.top + event.y
      };
      dragTarget = null;
      dragActive = false;

      if (raw && typeof raw.preventDefault === "function") {
        raw.preventDefault();
      }
      if (raw && typeof raw.stopPropagation === "function") {
        raw.stopPropagation();
      }
      window.addEventListener("pointermove", onPointerMove, { passive: false });
      window.addEventListener("pointerup", onPointerUp, { passive: false });
    });
  }

  // Convert pointer coordinates to graph coordinates.
  function getGraphCoords(clientX, clientY) {
    const rect = container.getBoundingClientRect();
    const x = clientX - rect.left;
    const y = clientY - rect.top;
    if (sigma && typeof sigma.viewportToGraph === "function") {
      return sigma.viewportToGraph({ x, y });
    }
    if (sigma && sigma.getCamera && typeof sigma.getCamera().viewportToGraph === "function") {
      return sigma.getCamera().viewportToGraph({ x, y });
    }
    return null;
  }

  function onPointerMove(event) {
    if (!dragNodeId) return;
    if (typeof event.preventDefault === "function") {
      event.preventDefault();
    }
    if (typeof event.stopPropagation === "function") {
      event.stopPropagation();
    }
    const coords = getGraphCoords(event.clientX, event.clientY);
    if (!coords) return;
    if (!dragActive) {
      const dx = event.clientX - (dragStart ? dragStart.x : event.clientX);
      const dy = event.clientY - (dragStart ? dragStart.y : event.clientY);
      if (Math.hypot(dx, dy) < 4) {
        return;
      }
      dragActive = true;
      releaseTimes.delete(dragNodeId);
      preserveView();
      stopLayout();
      if (sigma && typeof sigma.getCamera === "function") {
        const cam = sigma.getCamera();
        if (cam && typeof cam.disable === "function") {
          cam.disable();
        }
      }
    }
    dragTarget = coords;
    graph.setNodeAttribute(dragNodeId, "x", coords.x);
    graph.setNodeAttribute(dragNodeId, "y", coords.y);
    graph.setNodeAttribute(dragNodeId, "posAuto", false);
    ensureDragRelayout();
    sigma.refresh();
  }

  function onPointerUp() {
    if (!dragNodeId) return;
    const wasDragging = dragActive;
    if (wasDragging) {
      releaseTimes.set(dragNodeId, Date.now() + dragHoldMs);
    }
    dragNodeId = null;
    dragTarget = null;
    dragActive = false;
    window.removeEventListener("pointermove", onPointerMove);
    window.removeEventListener("pointerup", onPointerUp);
    if (sigma && typeof sigma.getCamera === "function") {
      const cam = sigma.getCamera();
      if (cam && typeof cam.enable === "function") {
        cam.enable();
      }
    }
    // Restart from the last pointer position, even if released between frames.
    if (wasDragging) runForceAtlas2();
  }

  // Sample once per layout. A release must never start a new simulation or
  // unpin a node halfway through the simulation that settles its neighbors.
  function nodeMobility(id, now) {
    const start = releaseTimes.get(id);
    if (start === undefined) return 1;
    if (now <= start) return 0;
    const t = (now - start) / dragReleaseMs;
    if (t >= 1) {
      releaseTimes.delete(id);
      return 1;
    }
    return t * t * (3 - 2 * t);
  }

  // Keep the simulation active while dragging, restarting as needed.
  function ensureDragRelayout() {
    if (!dragActive || !dragNodeId) return;
    if (layoutRunning) return;
    runForceAtlas2({ useWorker: false });
  }


  // Emit app-level event when a resource is clicked.
  function dispatchResourceClick(nodeId) {
    const resourceId = graph.getNodeAttribute(nodeId, "resourceId");
    const event = new CustomEvent("resource:click", {
      detail: {
        id: resourceId,
        nodeId: nodeId,
        attributes: graph.getNodeAttributes(nodeId)
      }
    });
    window.dispatchEvent(event);
    if (typeof window.onResourceClick === "function") {
      window.onResourceClick(resourceId, graph.getNodeAttributes(nodeId));
    }
  }

  // Emit app-level event when a node needs more edges.
  function dispatchNeedsEdges(nodeId) {
    const resourceId = graph.getNodeAttribute(nodeId, "resourceId");
    const event = new CustomEvent("resource:needs-edges", {
      detail: {
        id: resourceId,
        nodeId: nodeId,
        attributes: graph.getNodeAttributes(nodeId)
      }
    });
    window.dispatchEvent(event);
    if (typeof window.onResourceNeedsEdges === "function") {
      window.onResourceNeedsEdges(resourceId, graph.getNodeAttributes(nodeId));
    }
  }

  // Emit app-level event when edge loading times out.
  function dispatchEdgesTimeout(nodeId) {
    const resourceId = graph.getNodeAttribute(nodeId, "resourceId");
    const event = new CustomEvent("resource:edges-timeout", {
      detail: {
        id: resourceId,
        nodeId: nodeId,
        attributes: graph.getNodeAttributes(nodeId)
      }
    });
    window.dispatchEvent(event);
    if (typeof window.onResourceEdgesTimeout === "function") {
      window.onResourceEdgesTimeout(resourceId, graph.getNodeAttributes(nodeId));
    }
  }

  // Start a timeout to clear loading state if needed.
  function scheduleEdgesLoadingTimeout(nodeId) {
    if (edgesLoadingTimeoutMs <= 0) return;
    clearEdgesLoadingTimeout(nodeId);
    const timer = setTimeout(() => {
      if (!graph.hasNode(nodeId)) return;
      if (!graph.getNodeAttribute(nodeId, "edgesLoaded")) {
        graph.setNodeAttribute(nodeId, "edgesLoading", false);
        dispatchEdgesTimeout(nodeId);
      }
    }, edgesLoadingTimeoutMs);
    edgesLoadingTimers.set(String(nodeId), timer);
  }

  // Clear any active edge-loading timeout for a node.
  function clearEdgesLoadingTimeout(nodeId) {
    const key = String(nodeId);
    const timer = edgesLoadingTimers.get(key);
    if (timer) {
      clearTimeout(timer);
      edgesLoadingTimers.delete(key);
    }
  }

  // Update the side panel to reflect the current selection.
  // Update the side panel to reflect the current selection.
  function updateDetailPanel(nodeId) {
    if (!detailMeta || !detailBody) {
      return;
    }
    if (!nodeId) {
      detailMeta.textContent = "No selection";
      detailBody.textContent = "Click a node to view its details here.";
      return;
    }

    const attrs = graph.getNodeAttributes(nodeId);
    detailMeta.textContent = `Resource ${attrs.resourceId}`;
    detailBody.textContent = JSON.stringify(attrs, null, 2);
  }

  // Seed node positions so layouts have a stable start.
  function initializePositions() {
    const nodes = graph.nodes();
    const total = nodes.length;
    if (!total) return;

    let hasNonZero = false;
    nodes.forEach((nodeId) => {
      const x = graph.getNodeAttribute(nodeId, "x") || 0;
      const y = graph.getNodeAttribute(nodeId, "y") || 0;
      if (Math.abs(x) > 0.001 || Math.abs(y) > 0.001) {
        hasNonZero = true;
      }
    });

    if (hasNonZero || releaseTimes.size || dragActive) return;

    const centerX = 0;
    const centerY = 0;
    const radius = Math.max(2.5, total * 1.3);
    nodes.forEach((nodeId, index) => {
      const angle = (index / total) * Math.PI * 2;
      graph.setNodeAttribute(nodeId, "x", centerX + Math.cos(angle) * radius);
      graph.setNodeAttribute(nodeId, "y", centerY + Math.sin(angle) * radius);
    });
  }

  // Sigma normalizes coordinates against the node bounds on every refresh.
  // Freeze that transform before changing the graph, even if the camera is idle.
  function preserveView() {
    if (graph.order && !sigma.getCustomBBox()) {
      sigma.setCustomBBox(sigma.getBBox());
    }
  }

  // Only pan toward an overflowing edge when the clicked node is near it.
  // If the expansion is too large to fit, center the anchor on that axis.
  function expansionOffset(anchor, radius, min, max, length) {
    const padding = 16;
    const span = Math.max(max, anchor + radius) - Math.min(min, anchor - radius);
    if (anchor < length / 3 && min < 0) {
      return span + 2 * padding > length ? anchor - length / 2 : min - padding;
    }
    if (anchor > 2 * length / 3 && max > length) {
      return span + 2 * padding > length ? anchor - length / 2 : max + padding - length;
    }
    return 0;
  }

  // Automatic panning yields to manual navigation, including during undo.
  function viewUnchanged(previous, pendingView = null) {
    const camera = sigma.getCamera();
    const view = camera.isAnimated() ? pendingView : camera.getState();
    return view && Object.keys(view).every((key) => view[key] === previous[key]);
  }

  function expansionCenter(anchorId, createdNodes, index, target) {
    const anchor = sigma.getNodeDisplayData(anchorId);
    if (!anchor || anchor.hidden) return;
    const { width, height } = sigma.getDimensions();
    const { x, y } = sigma.framedGraphToViewport(anchor);
    if (x < 0 || x > width || y < 0 || y > height) return;

    const radius = sigma.scaleSize(anchor.size);
    let left = Infinity;
    let right = -Infinity;
    let top = Infinity;
    let bottom = -Infinity;
    for (const id of createdNodes) {
      const node = sigma.getNodeDisplayData(id);
      if (!node || node.hidden) continue;
      const i = index.get(id);
      const point = sigma.graphToViewport({ x: target.x[i], y: target.y[i] });
      const size = sigma.scaleSize(node.size);
      left = Math.min(left, point.x - size);
      right = Math.max(right, point.x + size);
      top = Math.min(top, point.y - size);
      bottom = Math.max(bottom, point.y + size);
    }

    const dx = expansionOffset(x, radius, left, right, width);
    const dy = expansionOffset(y, radius, top, bottom, height);
    if (dx || dy) {
      return sigma.viewportToFramedGraph({ x: width / 2 + dx, y: height / 2 + dy });
    }
  }

  // Fit the new positions in screen space, leaving the camera and node sizes
  // alone. Use one scale for both axes so the layout keeps its proportions.
  function fitLayout(nodes, positions, target) {
    const { width, height } = sigma.getDimensions();
    const panel = document.getElementById("active-resource");
    const availableWidth = width - (panel?.offsetWidth || 0);
    const padding = 32;
    const points = nodes.map((id, i) => sigma.graphToViewport({ x: target.x[i], y: target.y[i] }));
    let left = Infinity, right = -Infinity, top = Infinity, bottom = -Infinity;
    nodes.forEach((id, i) => {
      if (sigma.getNodeDisplayData(id).hidden) return;
      const { x, y } = points[i];
      left = Math.min(left, x);
      right = Math.max(right, x);
      top = Math.min(top, y);
      bottom = Math.max(bottom, y);
    });
    if (left === Infinity) return;
    const scale = Math.min(
      Math.max(1, availableWidth - 2 * padding) / (right - left || 1),
      Math.max(1, height - 2 * padding) / (bottom - top || 1)
    );
    points.forEach(({ x, y }, i) => {
      const point = sigma.viewportToGraph({
        x: availableWidth / 2 + (x - (left + right) / 2) * scale,
        y: height / 2 + (y - (top + bottom) / 2) * scale
      });
      const { mobility } = positions[i];
      target.x[i] += (point.x - target.x[i]) * mobility;
      target.y[i] += (point.y - target.y[i]) * mobility;
    });
  }

  function relayout() {
    if (!graph.order || dragActive) return;
    preserveView();
    // Undo must not restore positions from before an explicit rearrangement.
    for (const batch of batchHistory) {
      batch.moved.clear();
      batch.pan = null;
    }
    runForceAtlas2({ fitLayout: true });
  }

  function fitCamera() {
    if (!sigma) return;
    sigma.setCustomBBox(null);
    sigma.refresh();
    const camera = sigma.getCamera();
    if (typeof camera.animatedReset === "function") {
      camera.animatedReset();
      return;
    }
    if (typeof camera.reset === "function") {
      camera.reset();
      return;
    }
    if (typeof camera.setState === "function") {
      camera.setState({ x: 0, y: 0, ratio: 1 });
    }
  }

  // Stop any running layout animation loop.
  function stopLayout() {
    if (layoutFrame !== null) {
      cancelAnimationFrame(layoutFrame);
      layoutFrame = null;
    }
    layoutRunning = false;
    if (layoutWorker) {
      layoutWorker.terminate();
      layoutWorker = null;
    }
  }

  function runForceAtlas2(options = {}, batch) {
    const createdNodes = batch?.nodes;
    stopLayout();
    if (!graph.order) return;
    initializePositions();

    const nodes = graph.nodes();
    const index = new Map(nodes.map((id, i) => [id, i]));
    // Settled nodes yield to local collisions during expansion. Applying
    // gravity to them again would pull the entire graph inward.
    const expanding = !!createdNodes?.size && index.has(String(options.nearResourceId)) && !dragActive;
    const animateResult = expanding || options.fitLayout === true;
    const now = Date.now();
    const input = {
      animateResult,
      positions: nodes.map((id) => {
        const { x, y, size } = graph.getNodeAttributes(id);
        return {
          x, y, size,
          degree: graph.degree(id),
          mobility: nodeMobility(id, now),
          settled: expanding && !createdNodes.has(id)
        };
      }),
      edgePairs: graph.edges().map((id) => ({
        source: index.get(graph.source(id)),
        target: index.get(graph.target(id))
      })),
      settings: { ...layoutSettings, ...options },
      layoutGuard,
      anchor: options.nearResourceId == null ? undefined : index.get(String(options.nearResourceId))
    };
    const initialView = sigma.getCamera().getState();
    layoutRunning = true;

    const render = ({ x, y, done, failed }, progress = 1) => {
      if (failed) {
        stopLayout();
        return;
      }
      nodes.forEach((id, i) => {
        const position = input.positions[i];
        if (i === input.anchor || !position.mobility) return;
        if (position.settled && x[i] === position.x && y[i] === position.y) return;
        const current = progress === 1 ? { x: x[i], y: y[i] } : {
          x: position.x + (x[i] - position.x) * progress,
          y: position.y + (y[i] - position.y) * progress
        };
        if (position.settled) batch.moved.set(id, { position, current });
        graph.mergeNodeAttributes(id, current);
      });
      sigma.refresh();
      if (done && progress === 1) {
        stopLayout();
        if (dragActive) ensureDragRelayout();
      }
    };

    // For expansion and re-layout the solver runs off-screen. Move the camera, neighbors
    // and new nodes along the same easing curve, including collision corrections.
    function animateLayout(target) {
      const camera = sigma.getCamera();
      if (options.fitLayout) fitLayout(nodes, input.positions, target);
      let center = expanding && expansionCenter(nodes[input.anchor], createdNodes, index, target);
      let previous = initialView;
      const start = performance.now();
      const frame = (now) => {
        const t = Math.max(0, Math.min(1, (now - start) / 650));
        const progress = t * t * (3 - 2 * t);
        if (center) {
          if (!viewUnchanged(previous)) {
            center = null;
          } else {
            camera.setState({
              x: initialView.x + (center.x - initialView.x) * progress,
              y: initialView.y + (center.y - initialView.y) * progress
            });
            previous = camera.getState();
            batch.pan = { initialView, current: previous };
          }
        }
        render(target, progress);
        if (t < 1) layoutFrame = requestAnimationFrame(frame);
      };
      layoutFrame = requestAnimationFrame(frame);
    }

    // Stream live simulation frames for ordinary layouts. Animated transitions only
    // need the final coordinates, so avoid round trips for intermediate steps.
    if ((options.useWorker ?? defaultUseWorker) && !dragActive && typeof Worker !== "undefined") {
      try {
        const source = `
          const createLayout = ${createLayout.toString()};
          let next;
          self.onmessage = ({ data }) => {
            if (data) next = createLayout(data);
            let frame = next();
            while (data?.animateResult && !frame.done && !frame.failed) frame = next();
            self.postMessage(frame);
          };
        `;
        const url = URL.createObjectURL(new Blob([source], { type: "application/javascript" }));
        try {
          layoutWorker = new Worker(url);
        } finally {
          URL.revokeObjectURL(url);
        }
        const worker = layoutWorker;
        worker.onmessage = ({ data }) => {
          if (worker !== layoutWorker) return;
          if (animateResult && !data.failed) {
            worker.terminate();
            layoutWorker = null;
            animateLayout(data);
            return;
          }
          layoutFrame = requestAnimationFrame(() => {
            render(data);
            if (worker === layoutWorker) worker.postMessage(null);
          });
        };
        worker.onerror = () => {
          if (worker === layoutWorker) runForceAtlas2({ ...options, useWorker: false }, batch);
        };
        worker.postMessage(input);
        return;
      } catch (error) {
        // Worker creation can be blocked by the site's content security policy.
        layoutWorker?.terminate();
        layoutWorker = null;
      }
    }

    const next = createLayout(input);
    const step = () => {
      // Bound the synchronous work when workers are unavailable.
      const deadline = performance.now() + 8;
      let frame = next(index.get(dragNodeId), dragTarget);
      if (animateResult && !frame.failed) {
        while (!frame.done && !frame.failed && performance.now() < deadline) frame = next();
        if (frame.done) return animateLayout(frame);
      }
      if (!animateResult || frame.failed) render(frame);
      if (!frame.done && !frame.failed) layoutFrame = requestAnimationFrame(step);
    };
    layoutFrame = requestAnimationFrame(step);
  }

  // Keep this function self-contained. Its source also runs in the worker.
  function createLayout({ positions, edgePairs, settings, layoutGuard, anchor, animateResult }) {
    const {
      iterations, stepsPerFrame, gravity, scalingRatio, slowDown, strongGravityMode,
      attractScale, repelScale, gravityScale, nodePadding = 6, edgeAttractionWeight
    } = settings;
    const nodeCount = positions.length;
    const x = Float32Array.from(positions, (node) => node.x);
    const y = Float32Array.from(positions, (node) => node.y);
    const mobility = Float32Array.from(positions, (node) => node.mobility);
    const settled = positions.map((node) => node.settled);
    const dx = new Float32Array(nodeCount);
    const dy = new Float32Array(nodeCount);
    const mass = Float32Array.from(positions, (node) => 1 + node.degree);
    const sizeCache = Float32Array.from(positions, (node) => node.size || 6);
    const maxDegree = positions.reduce((max, node) => Math.max(max, node.degree), 0);
    const guardHighDegree = maxDegree > layoutGuard.maxDegreeSoftLimit;
    const guardManyNodes = nodeCount > layoutGuard.maxNodesSoftLimit;
    const guardScale = guardHighDegree || guardManyNodes;
    const safeAttractScale = guardScale ? attractScale * 0.5 : attractScale;
    const safeRepelScale = guardScale ? repelScale * 0.8 : repelScale;
    const safeGravityScale = guardScale ? gravityScale * 1.2 : gravityScale;
    const safeEdgeWeight = guardScale ? edgeAttractionWeight * 0.7 : edgeAttractionWeight;
    const safeIterations = guardScale ? Math.min(iterations, 120) : iterations;
    const safeStepsPerFrame = Math.max(1, guardScale ? Math.min(stepsPerFrame, 3) : stepsPerFrame);

    let iteration = 0;
    let settling = 0;
    const settleFrames = 16;

    return (dragIndex, dragTarget) => {
      if (anchor !== undefined) mobility[anchor] = 0;
      if (dragTarget && dragIndex !== undefined) {
        mobility[dragIndex] = 0;
        x[dragIndex] = dragTarget.x;
        y[dragIndex] = dragTarget.y;
      }
      for (let s = 0; s < safeStepsPerFrame && iteration < safeIterations; s += 1) {
        dx.fill(0);
        dy.fill(0);

        for (let i = 0; i < nodeCount; i += 1) {
          const xi = x[i];
          const yi = y[i];
          const si = sizeCache[i];
          for (let j = i + 1; j < nodeCount; j += 1) {
            if (settled[i] && settled[j]) continue;
            const rx = xi - x[j];
            const ry = yi - y[j];
            const dist = Math.sqrt(rx * rx + ry * ry) + 0.01;
            const minDist = (si + sizeCache[j] + nodePadding) / 2;
            const overlap = Math.max(0, minDist - dist);
            const overlapForce = overlap * overlap * 0.1;
            const repulsion = (scalingRatio * scalingRatio) / dist + overlapForce;
            const fx = (rx / dist) * repulsion;
            const fy = (ry / dist) * repulsion;
            dx[i] += fx * safeRepelScale;
            dy[i] += fy * safeRepelScale;
            dx[j] -= fx * safeRepelScale;
            dy[j] -= fy * safeRepelScale;
          }
        }

        for (let k = 0; k < edgePairs.length; k += 1) {
          const { source, target } = edgePairs[k];
          if (source === undefined || target === undefined) continue;
          const rx = x[source] - x[target];
          const ry = y[source] - y[target];
          const dist = Math.sqrt(rx * rx + ry * ry) + 0.01;
          const attraction = ((dist * dist) / scalingRatio) * safeEdgeWeight;
          const fx = (rx / dist) * attraction;
          const fy = (ry / dist) * attraction;
          dx[source] -= fx * safeAttractScale;
          dy[source] -= fy * safeAttractScale;
          dx[target] += fx * safeAttractScale;
          dy[target] += fy * safeAttractScale;
        }

        for (let i = 0; i < nodeCount; i += 1) {
          const dist = Math.sqrt(x[i] * x[i] + y[i] * y[i]) + 0.01;
          const gravityForce = strongGravityMode ? gravity : gravity * dist;
          dx[i] -= (x[i] / dist) * gravityForce * mass[i] * safeGravityScale;
          dy[i] -= (y[i] / dist) * gravityForce * mass[i] * safeGravityScale;
        }

        for (let i = 0; i < nodeCount; i += 1) {
          if (settled[i] || !mobility[i]) continue;
          const step = mobility[i] * 0.1 / (slowDown || 1);
          x[i] += dx[i] * step;
          y[i] += dy[i] * step;
          if (!Number.isFinite(x[i]) || !Number.isFinite(y[i])) return { failed: true };
        }
        iteration += 1;
      }

      if (iteration < safeIterations) return { x, y };

      // Reuse the force buffers as the starting positions for the final easing.
      // Keep both ends of the interpolation under the pointer while dragging.
      if (settling === 0) {
        dx.set(x);
        dy.set(y);
        applyNudge();
        if (animateResult) return { x, y, done: true };
      } else if (dragTarget && dragIndex !== undefined) {
        dx[dragIndex] = x[dragIndex];
        dy[dragIndex] = y[dragIndex];
      }
      settling += 1;
      const remaining = (1 - settling / settleFrames) ** 2;
      if (!remaining) return { x, y, done: true };
      return {
        x: x.map((value, i) => value + (dx[i] - value) * remaining),
        y: y.map((value, i) => value + (dy[i] - value) * remaining)
      };
    };

    // Let new nodes take most of the correction. Limit the total displacement
    // of an existing node to a quarter of its size, even in a dense cluster.
    function nudge(i, fx, fy) {
      if (!mobility[i]) return;
      const weight = settled[i] ? 0.25 * mobility[i] : mobility[i];
      x[i] += fx * weight;
      y[i] += fy * weight;
      if (settled[i]) {
        const offsetX = x[i] - dx[i];
        const offsetY = y[i] - dy[i];
        const distance = Math.hypot(offsetX, offsetY);
        const limit = sizeCache[i] * 0.25 * mobility[i];
        if (distance > limit) {
          x[i] = dx[i] + offsetX * limit / distance;
          y[i] = dy[i] + offsetY * limit / distance;
        }
      }
    }

    function applyNudge() {
      const passes = 6;
      for (let pass = 0; pass < passes; pass += 1) {
        for (let i = 0; i < nodeCount; i += 1) {
          const si = sizeCache[i];
          for (let j = i + 1; j < nodeCount; j += 1) {
            // Propagate pressure to nearby nodes only after a neighbor moved.
            if (settled[i] && settled[j] && x[i] === dx[i] && y[i] === dy[i]
                && x[j] === dx[j] && y[j] === dy[j]) continue;
            const rx = x[i] - x[j];
            const ry = y[i] - y[j];
            const dist = Math.sqrt(rx * rx + ry * ry) + 0.0001;
            const minDist = (si + sizeCache[j] + nodePadding) / 2;
            if (dist >= minDist) continue;
            const push = (minDist - dist) * 0.5;
            const fx = (rx / dist) * push;
            const fy = (ry / dist) * push;
            nudge(i, fx, fy);
            nudge(j, -fx, -fy);
          }
        }
      }
    }
  }

  // Map category names to default style hints.
  function resolveCategoryStyle(category) {
    if (!category) return null;
    const key = String(category).toLowerCase();
    const style = THEME_CATEGORY_STYLES[key];
    if (!style) return null;
    return {
      color: resolveCategoryColor(key),
      size: style.size
    };
  }

  // Bulk-add resources, optionally tracking created nodes.
  // Bulk-add resources, optionally tracking created nodes.
  function addResources(resources, createdNodes = null, nearResourceId = null) {
    resources.forEach((resource) => addResource(resource, createdNodes, nearResourceId));
  }

  // Insert or update a single node with current attributes.
  function addResource(resource, createdNodes = null, nearResourceId = null) {
    const nodeId = String(resource.id);
    const categoryStyle = resolveCategoryStyle(resource.category);
    const categoryId =
      resource.category_id !== undefined && resource.category_id !== null
        ? Number(resource.category_id)
        : null;
    const labelText =
      resource.label === undefined || resource.label === null || resource.label === ""
        ? String(resource.id)
        : String(resource.label);
    const displayLabel = truncateLabel(labelText, 30);
    if (graph.hasNode(nodeId)) {
      const updates = {
        label: displayLabel,
        fullLabel: labelText,
        resourceId: resource.id,
        category: resource.category || null,
        category_id: categoryId,
        // The server marks only the requested root as loaded. A neighbor
        // in this response may already have been expanded independently.
        edgesLoaded: nearResourceId == null ? resource.edgesLoaded : undefined,
        edgesLoading: resource.edgesLoading !== undefined ? Boolean(resource.edgesLoading) : undefined,
        size: resource.size || (categoryStyle && categoryStyle.size) || 8,
        color: resource.color || (categoryStyle && categoryStyle.color) || COLORS.nodeDefault,
        colorAuto: !resource.color
      };
      Object.entries(updates).forEach(([key, value]) => {
        if (value !== undefined) {
          graph.setNodeAttribute(nodeId, key, value);
        }
      });
      if (resource.edgesLoaded) markEdgesLoaded(nodeId);
      const x = Number(resource.x);
      const y = Number(resource.y);
      if (Number.isFinite(x) && Number.isFinite(y)) {
        graph.setNodeAttribute(nodeId, "x", x);
        graph.setNodeAttribute(nodeId, "y", y);
        graph.setNodeAttribute(nodeId, "posAuto", false);
      }
      return;
    }

    const position = resolveInitialPosition(resource, nearResourceId);
    const explicitPos = Number.isFinite(Number(resource.x)) && Number.isFinite(Number(resource.y));
    graph.addNode(nodeId, {
      label: displayLabel,
      fullLabel: labelText,
      resourceId: resource.id,
      category: resource.category || null,
      category_id: categoryId,
      edgesLoaded: Boolean(resource.edgesLoaded),
      edgesLoading: Boolean(resource.edgesLoading),
      size: resource.size || (categoryStyle && categoryStyle.size) || 8,
      color: resource.color || (categoryStyle && categoryStyle.color) || COLORS.nodeDefault,
      colorAuto: !resource.color,
      x: position.x,
      y: position.y,
      posAuto: !explicitPos
    });
    if (createdNodes) createdNodes.add(nodeId);
  }

  // Choose an initial position for a newly added node.
  function resolveInitialPosition(resource, nearResourceId = null) {
    const x = Number(resource.x);
    const y = Number(resource.y);
    if (Number.isFinite(x) && Number.isFinite(y)) {
      return { x, y };
    }

    if (nearResourceId !== null && graph.hasNode(String(nearResourceId))) {
      const nx = graph.getNodeAttribute(String(nearResourceId), "x") || 0;
      const ny = graph.getNodeAttribute(String(nearResourceId), "y") || 0;
      const jitter = 3;
      return {
        x: nx + (Math.random() - 0.5) * jitter,
        y: ny + (Math.random() - 0.5) * jitter
      };
    }

    const hint = pendingEdgeHints.get(String(resource.id));
    if (hint) {
      return {
        x: hint.x + (Math.random() - 0.5) * hint.jitter,
        y: hint.y + (Math.random() - 0.5) * hint.jitter
      };
    }

    const existing = graph.nodes();
    if (existing.length === 0) {
      return { x: 0, y: 0 };
    }

    let cx = 0;
    let cy = 0;
    existing.forEach((id) => {
      cx += graph.getNodeAttribute(id, "x") || 0;
      cy += graph.getNodeAttribute(id, "y") || 0;
    });
    cx /= existing.length;
    cy /= existing.length;

    const jitter = 8;
    return {
      x: cx + (Math.random() - 0.5) * jitter,
      y: cy + (Math.random() - 0.5) * jitter
    };
  }

  // Bulk-add edges, optionally tracking created edges.
  function addEdges(edges, createdEdges = null, createdNodes = null) {
    edges.forEach((edge) => addEdge(edge, createdEdges, createdNodes));
  }

  // Insert a single edge and ensure endpoints exist.
  function addEdge(edge, createdEdges = null, createdNodes = null) {
    const edgeId = edge.id !== undefined && edge.id !== null ? Number(edge.id) : null;
    const sourceId = String(edge.from);
    const targetId = String(edge.to);
    const predicateId =
      edge.predicate_id !== undefined && edge.predicate_id !== null
        ? Number(edge.predicate_id)
        : null;

    const hintJitter = 3;
    if (!graph.hasNode(sourceId) && graph.hasNode(targetId)) {
      pendingEdgeHints.set(sourceId, {
        x: graph.getNodeAttribute(targetId, "x") || 0,
        y: graph.getNodeAttribute(targetId, "y") || 0,
        jitter: hintJitter
      });
    }
    if (!graph.hasNode(targetId) && graph.hasNode(sourceId)) {
      pendingEdgeHints.set(targetId, {
        x: graph.getNodeAttribute(sourceId, "x") || 0,
        y: graph.getNodeAttribute(sourceId, "y") || 0,
        jitter: hintJitter
      });
    }

    if (!graph.hasNode(sourceId)) {
      addResource({ id: edge.from }, createdNodes);
    }
    if (!graph.hasNode(targetId)) {
      addResource({ id: edge.to }, createdNodes);
    }

    const edgeKey = edgeId;
    if (graph.hasEdge(edgeKey)) return;
    graph.addEdgeWithKey(edgeKey, sourceId, targetId, {
      label: edge.label || "rel",
      predicate_id: predicateId,
      color: edge.color || COLORS.edgeDefault,
      colorAuto: !edge.color,
      size: edge.size || 1,
      type: "arrow"
    });
    if (createdEdges) createdEdges.add(edgeKey);
  }

  // Replace the graph with a new baseline dataset.
  function setGraph(data) {
    resetGraph();
    baseGraphSaved = false;
    setHiddenCategories((data && data.hiddenCategories) || []);
    setHiddenPredicates((data && data.hiddenPredicates) || []);
    const useWorker = data.useWorker === true;
    enqueueBatch({
      nodes: data.nodes || [],
      edges: data.edges || [],
      runLayout: true,
      resetHistory: true,
      useWorker
    });
    setDefaultUseWorker(useWorker);
    if (data && data.startNodeId !== undefined && data.startNodeId !== null) {
      startNodeId = String(data.startNodeId);
    }
    if (data && data.setActiveToStart === true && data.startNodeId !== undefined && data.startNodeId !== null) {
      scheduleActiveStart(data.startNodeId);
    }
  }

  // Clear the graph and reset UI state.
  function resetGraph() {
    dismissWarning();
    hoverNodeId = null;
    hoverEdgeId = null;
    activeNodeId = null;
    edgeCounter = 0;
    batchQueue = null;
    batchHistory.length = 0;
    baseGraphSaved = false;
    releaseTimes.clear();
    graph.clear();
    updateDetailPanel(null);
    stopLayout();
    fitCamera();
  }

  // Append a batch of nodes/edges and relayout.
  function applyIncrementalUpdate(update) {
    enqueueBatch({
      nodes: update.nodes || [],
      edges: update.edges || [],
      runLayout: true,
      isTruncated: update.isTruncated,
      nearResourceId: update.nearResourceId ?? null,
      useWorker: update.useWorker ?? null
    });
  }

  // Mark resources as fully loaded and clear loading state.
  function markEdgesLoaded(resourceIds, loaded = true) {
    const ids = Array.isArray(resourceIds) ? resourceIds : [resourceIds];
    ids.forEach((id) => {
      const nodeId = String(id);
      if (!graph.hasNode(nodeId)) return;
      graph.setNodeAttribute(nodeId, "edgesLoaded", Boolean(loaded));
      if (loaded) {
        graph.setNodeAttribute(nodeId, "edgesLoading", false);
        clearEdgesLoadingTimeout(nodeId);
      }
    });
  }

  // Mark resources as loading and schedule timeout.
  function markEdgesLoading(resourceIds, loading = true) {
    const ids = Array.isArray(resourceIds) ? resourceIds : [resourceIds];
    ids.forEach((id) => {
      const nodeId = String(id);
      if (!graph.hasNode(nodeId)) return;
      graph.setNodeAttribute(nodeId, "edgesLoading", Boolean(loading));
      if (loading) {
        scheduleEdgesLoadingTimeout(nodeId);
      } else {
        clearEdgesLoadingTimeout(nodeId);
      }
    });
  }

  // Configure the edge-loading timeout duration.
  function setEdgesLoadingTimeout(ms) {
    edgesLoadingTimeoutMs = Math.max(0, Number(ms) || 0);
  }

  // Set the start node for path highlighting.
  function setStartNode(resourceId) {
    if (resourceId === undefined || resourceId === null) {
      startNodeId = null;
      clearPathHighlight();
      clearFocusSets();
      sigma.refresh();
      return;
    }
    const nodeId = String(resourceId);
    if (!graph.hasNode(nodeId)) return;
    startNodeId = nodeId;
    updatePathHighlight();
    updateFocusSets();
    sigma.refresh();
  }

  // Compute and flag the active-to-start path edges.
  // Compute and flag the active-to-start path edges.
  function updatePathHighlight() {
    clearPathHighlight();
    activePathCache = { edges: [], nodes: [] };
    if (!activeNodeId || !startNodeId) return;

    const { found, prevEdge, prevNode } = findWeightedPath(startNodeId, activeNodeId);
    if (!found) return;

    let cursor = activeNodeId;
    const nodePath = [graph.getNodeAttribute(activeNodeId, "resourceId")];
    const edgePath = [];
    while (cursor !== startNodeId) {
      const edgeId = prevEdge.get(cursor);
      const fromNode = prevNode.get(cursor);
      if (edgeId === undefined || fromNode === undefined) break;
      graph.setEdgeAttribute(edgeId, "pathActive", true);
      const from = graph.source(edgeId);
      const to = graph.target(edgeId);
      edgePath.push({
        id: edgeId,
        from: graph.getNodeAttribute(from, "resourceId"),
        to: graph.getNodeAttribute(to, "resourceId"),
        predicate_id: graph.getEdgeAttribute(edgeId, "predicate_id")
      });
      nodePath.push(graph.getNodeAttribute(fromNode, "resourceId"));
      cursor = fromNode;
    }
    activePathCache = {
      edges: edgePath.reverse(),
      nodes: nodePath.reverse()
    };
  }

  function getActivePath() {
    return activePathCache.edges;
  }

  function getActivePathNodes() {
    return activePathCache.nodes;
  }

  // Compute and flag the active-to-hover path edges.
  // Compute and flag the active-to-hover path edges.
  function updateHoverPathHighlight() {
    clearHoverPathHighlight();
    if (!activeNodeId || !hoverNodeId) return;
    if (activeNodeId === hoverNodeId) return;
    const { found, prevEdge, prevNode } = findWeightedPath(activeNodeId, hoverNodeId);
    if (!found) return;
    let cursor = hoverNodeId;
    while (cursor !== activeNodeId) {
      const edgeId = prevEdge.get(cursor);
      const fromNode = prevNode.get(cursor);
      if (edgeId === undefined || fromNode === undefined) break;
      graph.setEdgeAttribute(edgeId, "pathHover", true);
      cursor = fromNode;
    }
  }

  // Clear path highlight flags from edges.
  function clearPathHighlight() {
    graph.forEachEdge((edgeId) => {
      if (graph.getEdgeAttribute(edgeId, "pathActive")) {
        graph.setEdgeAttribute(edgeId, "pathActive", false);
      }
    });
    activePathCache = { edges: [], nodes: [] };
  }

  // Clear hover-path highlight flags from edges.
  function clearHoverPathHighlight() {
    graph.forEachEdge((edgeId) => {
      if (graph.getEdgeAttribute(edgeId, "pathHover")) {
        graph.setEdgeAttribute(edgeId, "pathHover", false);
      }
    });
  }

  // Check whether an edge is currently hidden because its predicate is filtered out.
  function isEdgeHiddenByPredicate(edgeId) {
    const predicateId = graph.getEdgeAttribute(edgeId, "predicate_id");
    if (predicateId === undefined || predicateId === null) return false;
    const key = Number(predicateId);
    if (!Number.isFinite(key)) return false;
    return predicateVisibility.get(key) === false;
  }

  // Check whether a node is currently hidden because its category is filtered out.
  function isNodeHiddenByCategory(nodeId) {
    const categoryId = graph.getNodeAttribute(nodeId, "category_id");
    if (categoryId === undefined || categoryId === null) return false;
    const key = Number(categoryId);
    if (!Number.isFinite(key)) return false;
    return resourceCategoryVisibility.get(key) === false;
  }

  // Find a lowest-cost path while preferring graph elements that are still visible.
  function findWeightedPathInternal(fromNode, toNode, allowHiddenFilters) {
    const dist = new Map();
    const prevEdge = new Map();
    const prevNode = new Map();
    const visited = new Set();
    const queue = [{ node: fromNode, cost: 0 }];
    dist.set(fromNode, 0);

    while (queue.length) {
      queue.sort((a, b) => a.cost - b.cost);
      const { node: current, cost } = queue.shift();
      if (visited.has(current)) continue;
      visited.add(current);
      if (current === toNode) break;

      graph.forEachEdge(current, (edgeId, attrs, source, target) => {
        if (!allowHiddenFilters && isEdgeHiddenByPredicate(edgeId)) {
          return;
        }
        const neighbor = source === current ? target : source;
        if (
          !allowHiddenFilters &&
          neighbor !== toNode &&
          isNodeHiddenByCategory(neighbor)
        ) {
          return;
        }
        const stepCost = source === current ? pathWeights.outgoing : pathWeights.incoming;
        const nextCost = cost + stepCost;
        if (!dist.has(neighbor) || nextCost < dist.get(neighbor)) {
          dist.set(neighbor, nextCost);
          prevNode.set(neighbor, current);
          prevEdge.set(neighbor, edgeId);
          queue.push({ node: neighbor, cost: nextCost });
        }
      });
    }

    return { found: dist.has(toNode), prevEdge, prevNode };
  }

  // Find a lowest-cost path where outgoing edges cost 1 and incoming cost 10.
  function findWeightedPath(fromNode, toNode) {
    const visiblePath = findWeightedPathInternal(fromNode, toNode, false);
    if (visiblePath.found) return visiblePath;
    if (!allowHiddenFilteredPaths) return visiblePath;
    return findWeightedPathInternal(fromNode, toNode, true);
  }

  // Compute focus sets for dimming/hiding behavior.
  function updateFocusSets() {
    focusNodes.clear();
    focusEdges.clear();
    const activeAnchor = activeNodeId;
    const hoverAnchor = hoverNodeId;

    if (hoverAnchor) {
      if (!pathOnlyMode) {
        focusNodes.add(hoverAnchor);
        if (activeAnchor) focusNodes.add(activeAnchor);
        if (startNodeId) focusNodes.add(startNodeId);
        graph.forEachEdge(hoverAnchor, (edgeId, attrs, source, target) => {
          focusEdges.add(edgeId);
          focusNodes.add(source);
          focusNodes.add(target);
        });
        graph.forEachEdge((edgeId) => {
          if (graph.getEdgeAttribute(edgeId, "pathActive") || graph.getEdgeAttribute(edgeId, "pathHover")) {
            focusEdges.add(edgeId);
            const source = graph.source(edgeId);
            const target = graph.target(edgeId);
            focusNodes.add(source);
            focusNodes.add(target);
          }
        });
        return;
      }
      focusNodes.add(hoverAnchor);
      if (startNodeId) focusNodes.add(startNodeId);
      if (showActiveNeighborsInPathOnly) {
        graph.forEachEdge(hoverAnchor, (edgeId, attrs, source, target) => {
          focusEdges.add(edgeId);
          focusNodes.add(source);
          focusNodes.add(target);
        });
      }
      graph.forEachEdge((edgeId) => {
        if (graph.getEdgeAttribute(edgeId, "pathActive") || graph.getEdgeAttribute(edgeId, "pathHover")) {
          focusEdges.add(edgeId);
          const source = graph.source(edgeId);
          const target = graph.target(edgeId);
          focusNodes.add(source);
          focusNodes.add(target);
        }
      });
      return;
    }

    const anchor = activeAnchor;
    if (!anchor) return;

    focusNodes.add(anchor);
    if (startNodeId) focusNodes.add(startNodeId);

    if (!pathOnlyMode || showActiveNeighborsInPathOnly) {
    graph.forEachEdge(anchor, (edgeId, attrs, source, target) => {
      if (!pathOnlyMode && !showActiveConnectionsInNormal) {
        return;
      }
      focusEdges.add(edgeId);
      focusNodes.add(source);
      focusNodes.add(target);
    });
    }

    graph.forEachEdge((edgeId) => {
      if (graph.getEdgeAttribute(edgeId, "pathActive")) {
        focusEdges.add(edgeId);
        const source = graph.source(edgeId);
        const target = graph.target(edgeId);
        focusNodes.add(source);
        focusNodes.add(target);
      }
    });
  }

  // Clear focus sets so everything renders normally.
  function clearFocusSets() {
    focusNodes.clear();
    focusEdges.clear();
  }

  // Toggle whether only path-related elements are visible.
  function setPathOnlyMode(enabled) {
    pathOnlyMode = Boolean(enabled);
    togglePathOnlyButton?.setAttribute("aria-pressed", String(pathOnlyMode));
    togglePathOnlyButton?.classList.toggle("is-active", pathOnlyMode);
    if (pathOnlyMode) {
      showActiveNeighborsInPathOnly = false;
    }
    updateFocusSets();
    sigma.refresh();
  }

  // Show or hide nodes by category id.
  function setCategoryVisibility(categoryId, visible) {
    if (categoryId === undefined || categoryId === null) return;
    const key = Number(categoryId);
    if (!Number.isFinite(key)) return;
    resourceCategoryVisibility.set(key, Boolean(visible));
    applyVisibility();
  }

  // Convenience wrapper to hide a category.
  function hideCategory(categoryId) {
    setCategoryVisibility(categoryId, false);
  }

  // Convenience wrapper to show a category.
  function showCategory(categoryId) {
    setCategoryVisibility(categoryId, true);
  }

  // Return the list of currently hidden categories.
  function getHiddenCategories() {
    const hidden = [];
    resourceCategoryVisibility.forEach((visible, key) => {
      if (visible === false) hidden.push(key);
    });
    return hidden.sort((a, b) => a - b);
  }

  // Replace the hidden-category list with a new set of ids.
  function setHiddenCategories(categoryIds) {
    resourceCategoryVisibility.clear();
    if (Array.isArray(categoryIds)) {
      categoryIds.forEach((id) => {
        const key = Number(id);
        if (Number.isFinite(key)) {
          resourceCategoryVisibility.set(key, false);
        }
      });
    }
    applyVisibility();
  }

  // Show or hide edges by predicate id.
  function setPredicateVisibility(predicateId, visible) {
    if (predicateId === undefined || predicateId === null) return;
    const key = Number(predicateId);
    if (!Number.isFinite(key)) return;
    predicateVisibility.set(key, Boolean(visible));
    applyVisibility();
  }

  // Convenience wrapper to hide a predicate.
  function hidePredicate(predicateId) {
    setPredicateVisibility(predicateId, false);
  }

  // Convenience wrapper to show a predicate.
  function showPredicate(predicateId) {
    setPredicateVisibility(predicateId, true);
  }

  // Return the list of currently hidden predicates.
  function getHiddenPredicates() {
    const hidden = [];
    predicateVisibility.forEach((visible, key) => {
      if (visible === false) hidden.push(key);
    });
    return hidden.sort((a, b) => a - b);
  }

  // Replace the hidden-predicate list with a new set of ids.
  function setHiddenPredicates(predicateIds) {
    predicateVisibility.clear();
    if (Array.isArray(predicateIds)) {
      predicateIds.forEach((id) => {
        const key = Number(id);
        if (Number.isFinite(key)) {
          predicateVisibility.set(key, false);
        }
      });
    }
    applyVisibility();
  }

  // Apply category/predicate visibility to nodes and edges.
  function applyVisibility() {
    graph.forEachNode((nodeId, attrs) => {
      const categoryId =
        attrs.category_id !== undefined && attrs.category_id !== null
          ? Number(attrs.category_id)
          : null;
      const isVisible =
        categoryId !== null ? resourceCategoryVisibility.get(categoryId) !== false : true;
      graph.setNodeAttribute(nodeId, "hidden", !isVisible);
    });

    graph.forEachEdge((edgeId) => {
      const sourceId = graph.source(edgeId);
      const targetId = graph.target(edgeId);
      const sourceHidden = graph.getNodeAttribute(sourceId, "hidden");
      const targetHidden = graph.getNodeAttribute(targetId, "hidden");
      const predicateId =
        graph.getEdgeAttribute(edgeId, "predicate_id") !== undefined &&
        graph.getEdgeAttribute(edgeId, "predicate_id") !== null
          ? Number(graph.getEdgeAttribute(edgeId, "predicate_id"))
          : null;
      const predicateHidden =
        predicateId !== null ? predicateVisibility.get(predicateId) === false : false;
      graph.setEdgeAttribute(edgeId, "hidden", Boolean(sourceHidden || targetHidden || predicateHidden));
    });

    graph.forEachNode((nodeId) => {
      const hasAnyEdge = graph.degree(nodeId) > 0;
      if (!hasAnyEdge) return;
      let hasVisibleEdge = false;
      graph.forEachEdge(nodeId, (edgeId, attrs) => {
        if (!attrs.hidden) {
          hasVisibleEdge = true;
        }
      });
      if (!hasVisibleEdge) {
        graph.setNodeAttribute(nodeId, "hidden", true);
      }
    });
    sigma.refresh();
  }

  // Match the survey undo banner. Keep it available while reading or tabbing.
  const warning = document.getElementById("graph-warning");
  const warningBack = document.getElementById("graph-warning-back");
  let warningTimer;

  function dismissWarning() {
    clearTimeout(warningTimer);
    if (warning) warning.hidden = true;
  }

  function expireWarning() {
    clearTimeout(warningTimer);
    if (!warning.hidden && !warning.matches(":hover, :focus-within")) {
      warningTimer = setTimeout(dismissWarning, 15000);
    }
  }

  if (warning) {
    warningBack.addEventListener("click", stepBack);
    document.getElementById("graph-warning-dismiss").addEventListener("click", dismissWarning);
    warning.addEventListener("mouseenter", () => clearTimeout(warningTimer));
    warning.addEventListener("focusin", () => clearTimeout(warningTimer));
    warning.addEventListener("mouseleave", expireWarning);
    warning.addEventListener("focusout", () => queueMicrotask(expireWarning));
  }

  // Undo the last batch insertion while preserving the base graph.
  function stepBack() {
    const batch = batchHistory.pop();
    if (!batch) return false;
    dismissWarning();
    stopLayout();
    hoverNodeId = null;
    hoverEdgeId = null;
    preserveView();
    graph.forEachNode((nodeId) => {
      graph.setNodeAttribute(nodeId, "edgesLoaded", false);
      graph.setNodeAttribute(nodeId, "edgesLoading", false);
      clearEdgesLoadingTimeout(nodeId);
    });
    batch.edges.forEach((edgeId) => {
      if (graph.hasEdge(edgeId)) {
        graph.dropEdge(edgeId);
      }
    });
    batch.nodes.forEach((nodeId) => {
      if (graph.hasNode(nodeId)) {
        releaseTimes.delete(nodeId);
        graph.dropNode(nodeId);
      }
    });
    // Restore only the positions this expansion changed and the user left alone.
    for (const [id, { position, current }] of batch.moved) {
      const { x, y } = graph.getNodeAttributes(id);
      if (x === current.x && y === current.y) {
        graph.mergeNodeAttributes(id, { x: position.x, y: position.y });
      }
    }
    // Consecutive clicks can arrive before the previous undo pan has finished.
    if (batch.pan && viewUnchanged(batch.pan.current, undoView)) {
      const target = batch.pan.initialView;
      sigma.getCamera().animate(target, { duration: 300 }, () => { undoView = null; });
      undoView = target;
    }
    activeNodeId = null;
    updateDetailPanel(null);
    clearFocusSets();
    applyVisibility();
    return true;
  }

  // Queue batched inserts to keep rendering responsive.
  function enqueueBatch(payload) {
    if (!batchQueue) {
      preserveView();
      batchQueue = {
        nodes: [],
        edges: [],
        runLayout: false,
        resetHistory: false,
        createdNodes: new Set(),
        createdEdges: new Set(),
        nearResourceId: null,
        useWorker: defaultUseWorker
      };
    }
    if (payload.nodes && payload.nodes.length) {
      batchQueue.nodes.push(...payload.nodes);
    }
    if (payload.edges && payload.edges.length) {
      batchQueue.edges.push(...payload.edges);
    }
    if (payload.runLayout) {
      batchQueue.runLayout = true;
    }
    if (payload.isTruncated) batchQueue.isTruncated = true;
    if (payload.resetHistory) {
      batchQueue.resetHistory = true;
    }
    if (payload.useWorker !== undefined && payload.useWorker !== null) {
      batchQueue.useWorker = Boolean(payload.useWorker);
    }
    if (payload.nearResourceId !== undefined) {
      batchQueue.nearResourceId = payload.nearResourceId;
    }
    if (!batchQueue.scheduled) {
      batchQueue.scheduled = true;
      requestAnimationFrame(processBatchQueue);
    }
  }

  // Process queued batches and trigger layout when done.
  function processBatchQueue() {
    if (!batchQueue) return;
    const { nodes, edges } = batchQueue;
    const createdNodes = batchQueue.createdNodes;
    const createdEdges = batchQueue.createdEdges;
    const nodesChunk = nodes.splice(0, batchSettings.nodesPerBatch);
    const edgesChunk = edges.splice(0, batchSettings.edgesPerBatch);

    if (nodesChunk.length) addResources(nodesChunk, createdNodes, batchQueue.nearResourceId);
    if (edgesChunk.length) addEdges(edgesChunk, createdEdges, createdNodes);
    if (nodesChunk.length || edgesChunk.length) {
      applyVisibility();
    }
    sigma.refresh();

    if (pendingEdgeHints.size) {
      pendingEdgeHints.clear();
    }

    if (nodes.length || edges.length) {
      requestAnimationFrame(processBatchQueue);
      return;
    }

    const shouldRunLayout = batchQueue.runLayout;
    const { useWorker, nearResourceId } = batchQueue;
    const activateStart = batchQueue.activateStart;
    if (batchQueue.resetHistory) {
      batchHistory.length = 0;
      baseGraphSaved = false;
    }
    const batch = { nodes: createdNodes, edges: createdEdges, moved: new Map() };
    const changed = createdNodes.size || createdEdges.size;
    if (changed) {
      dismissWarning();
      if (!baseGraphSaved) {
        baseGraphSaved = true;
      } else {
        batchHistory.push(batch);
      }
    }
    if (warning && batchQueue.isTruncated) {
      warningBack.hidden = !changed || !batchHistory.length;
      warning.hidden = false;
      expireWarning();
    }
    batchQueue = null;
    if (shouldRunLayout && (nearResourceId == null || createdNodes.size)) {
      runForceAtlas2({ useWorker, nearResourceId }, batch);
    }
    if (activateStart && startNodeId) {
      setActiveResource(startNodeId);
    }
  }

  function scheduleActiveStart(startId) {
    if (!batchQueue) {
      batchQueue = {
        nodes: [],
        edges: [],
        runLayout: false,
        resetHistory: false,
        createdNodes: new Set(),
        createdEdges: new Set(),
        nearResourceId: null,
        useWorker: defaultUseWorker,
        activateStart: true
      };
      if (!batchQueue.scheduled) {
        batchQueue.scheduled = true;
        requestAnimationFrame(processBatchQueue);
      }
    } else {
      batchQueue.activateStart = true;
    }
    startNodeId = String(startId);
    suppressInitialFocus = true;
  }

  // Clamp labels to a reasonable length for display.
  function truncateLabel(text, maxLength) {
    if (!text) return "";
    const normalized = String(text);
    if (normalized.length <= maxLength) return normalized;
    return `${normalized.slice(0, Math.max(0, maxLength - 1))}…`;
  }

  // Programmatically activate a resource and update UI state.
  function setActiveResource(resourceId) {
    const nodeId = String(resourceId);
    if (!graph.hasNode(nodeId)) return false;
    activeNodeId = nodeId;
    updateDetailPanel(nodeId);
    if (suppressInitialFocus) {
      clearFocusSets();
      suppressInitialFocus = false;
    } else {
      updateFocusSets();
    }
    sigma.refresh();
    updatePathHighlight();
    dispatchActiveResourceChange(nodeId);
    dispatchResourceClick(nodeId);
    if (
      !graph.getNodeAttribute(nodeId, "edgesLoaded") &&
      !graph.getNodeAttribute(nodeId, "edgesLoading")
    ) {
      graph.setNodeAttribute(nodeId, "edgesLoading", true);
      scheduleEdgesLoadingTimeout(nodeId);
      dispatchNeedsEdges(nodeId);
    }
    return true;
  }

  // Emit an event when the active resource changes.
  function dispatchActiveResourceChange(nodeId) {
    const resourceId = graph.getNodeAttribute(nodeId, "resourceId");
    const event = new CustomEvent("resource:active-change", {
      detail: {
        id: resourceId,
        nodeId: nodeId,
        attributes: graph.getNodeAttributes(nodeId),
        path: getActivePath(),
        pathNodes: getActivePathNodes()
      }
    });
    window.dispatchEvent(event);
    if (typeof window.onResourceActiveChange === "function") {
      window.onResourceActiveChange(resourceId, graph.getNodeAttributes(nodeId), getActivePath());
    }
  }

  // Return rich info for a node, including connected edges.
  function getNodeInfo(resourceId) {
    const nodeId = String(resourceId);
    if (!graph.hasNode(nodeId)) return null;
    const attrs = graph.getNodeAttributes(nodeId);
    const inEdges = [];
    const outEdges = [];
    graph.forEachInEdge(nodeId, (edgeId, edgeAttrs, source, target, sourceAttrs, targetAttrs) => {
      inEdges.push({
        id: edgeId,
        from: source,
        to: target,
        attributes: edgeAttrs
      });
    });
    graph.forEachOutEdge(
      nodeId,
      (edgeId, edgeAttrs, source, target, sourceAttrs, targetAttrs) => {
        outEdges.push({
          id: edgeId,
          from: source,
          to: target,
          attributes: edgeAttrs
        });
      }
    );
    return {
      id: nodeId,
      attributes: attrs,
      incomingEdges: inEdges,
      outgoingEdges: outEdges
    };
  }

  // Return rich info for an edge and its endpoints.
  function getEdgeInfo(edgeId) {
    const edgeKey = Number(edgeId);
    if (!Number.isFinite(edgeKey)) return null;
    if (!graph.hasEdge(edgeKey)) return null;
    const attrs = graph.getEdgeAttributes(edgeKey);
    const source = graph.source(edgeKey);
    const target = graph.target(edgeKey);
    return {
      id: edgeKey,
      from: source,
      to: target,
      attributes: attrs
    };
  }

  // Reload CSS-driven colors and refresh the renderer.
  function refreshColors() {
    COLORS = resolveColors();
    graph.forEachNode((nodeId, attrs) => {
      if (attrs.colorAuto === false) return;
      const categoryStyle = resolveCategoryStyle(attrs.category);
      graph.setNodeAttribute(nodeId, "color", (categoryStyle && categoryStyle.color) || COLORS.nodeDefault);
    });
    graph.forEachEdge((edgeId, attrs) => {
      if (attrs.colorAuto === false) return;
      graph.setEdgeAttribute(edgeId, "color", COLORS.edgeDefault);
    });
    if (sigma) {
      sigma.setSettings({
        defaultNodeColor: COLORS.nodeDefault,
        defaultEdgeColor: COLORS.edgeDefault,
        defaultLabelColor: COLORS.label,
        labelColor: { color: COLORS.label },
        edgeLabelColor: { color: COLORS.muted }
      });
      sigma.refresh();
    }
  }

  // Watch the Bootstrap theme attribute so graph colors stay in sync.
  function ensureThemeObserver() {
    if (themeObserver) return;
    themeObserver = new MutationObserver((mutations) => {
      for (const mutation of mutations) {
        if (mutation.type === "attributes" && mutation.attributeName === "data-bs-theme") {
          refreshColors();
          break;
        }
      }
    });
    themeObserver.observe(document.documentElement, {
      attributes: true,
      attributeFilter: ["data-bs-theme"]
    });
  }

  function setDefaultUseWorker(enabled) {
    defaultUseWorker = Boolean(enabled);
  }

  function setPathWeights({ outgoing, incoming }) {
    if (Number.isFinite(outgoing)) {
      pathWeights.outgoing = outgoing;
    }
    if (Number.isFinite(incoming)) {
      pathWeights.incoming = incoming;
    }
    updatePathHighlight();
    updateHoverPathHighlight();
    updateFocusSets();
    if (sigma) sigma.refresh();
  }

  // Control whether hidden categories/predicates may be used as a fallback during pathfinding.
  function setAllowHiddenFilteredPaths(enabled) {
    allowHiddenFilteredPaths = Boolean(enabled);
    updatePathHighlight();
    updateHoverPathHighlight();
    updateFocusSets();
    if (sigma) sigma.refresh();
  }

  ensureSigma();
  ensureThemeObserver();

  if (resetButton) {
    resetButton.addEventListener("click", () => resetGraph());
  }
  if (stepBackButton) {
    stepBackButton.addEventListener("click", () => stepBack());
  }
  if (relayoutButton) {
    relayoutButton.addEventListener("click", relayout);
  }
  if (zoomInButton) {
    zoomInButton.addEventListener("click", () => zoomBy(1.2));
  }
  if (zoomOutButton) {
    zoomOutButton.addEventListener("click", () => zoomBy(0.8));
  }
  if (togglePathOnlyButton) {
    togglePathOnlyButton.addEventListener("click", () => {
      setPathOnlyMode(!pathOnlyMode);
    });
  }

  // Adjust the camera zoom with sensible fallbacks.
  function zoomBy(factor) {
    if (!sigma || !sigma.getCamera) return;
    const camera = sigma.getCamera();
    if (typeof camera.animatedZoom === "function") {
      camera.animatedZoom(factor);
      return;
    }

    const state = camera.getState ? camera.getState() : { ratio: 1, x: 0, y: 0 };
    const currentRatio = state.ratio || 1;
    const nextRatio = currentRatio / factor;

    if (typeof camera.animate === "function") {
      camera.animate({ ratio: nextRatio });
      return;
    }

    if (typeof camera.setState === "function") {
      camera.setState({ ratio: nextRatio });
    }
  }

  window.ResourceGraph = {
    setGraph,
    resetGraph,
    addResources,
    addEdges,
    applyIncrementalUpdate,
    enqueueBatch,
    stepBack,
    setCategoryVisibility,
    hideCategory,
    showCategory,
    getHiddenCategories,
    setHiddenCategories,
    setPredicateVisibility,
    hidePredicate,
    showPredicate,
    getHiddenPredicates,
    setHiddenPredicates,
    markEdgesLoaded,
    markEdgesLoading,
    setEdgesLoadingTimeout,
    runLayout: runForceAtlas2,
    relayout,
    setActiveResource,
    setStartNode,
    setPathOnlyMode,
    getNodeInfo,
    getEdgeInfo,
    refreshColors,
    setDefaultUseWorker,
    setPathWeights,
    setAllowHiddenFilteredPaths,
    fitCamera,
    refresh() {
      if (sigma) sigma.refresh();
    }
  };
})();
