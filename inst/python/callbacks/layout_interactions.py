"""Layout interaction callbacks for sidebar and clientside UI behavior."""

import json
from typing import Optional

from dash import Input, Output, State, clientside_callback

from config.constants import HERITAGE_COLORS, HERITAGE_ORDER
from utils.helpers import format_heritage_label


_COMPOSITE_EXPORT_DOMAIN_ITEMS_JSON = json.dumps([
    {
        "label": format_heritage_label(heritage),
        "color": HERITAGE_COLORS[heritage],
    }
    for heritage in HERITAGE_ORDER
    if heritage in HERITAGE_COLORS
])


# One controller handles tab returns, new figures and wrapper-width changes.
# It owns the graph's on-screen size; surrounding controls remain normal flow.
_COMPOSITE_RESIZE_JS = r"""
function(tabValue, figureState) {
    var state = window.__ccvCompositeSizing;
    if (!state) {
        state = window.__ccvCompositeSizing = {
            active: false, policy: null, timers: [], busy: false, pending: false,
            wrapper: null, container: null, observedWidth: null
        };
        state.cancel = function() {
            state.timers.forEach(clearTimeout);
            state.timers = [];
        };
        state.measure = function(redraw) {
            if (!state.active || !window.Plotly) return;
            var wrapper = document.getElementById("composite-plot");
            var container = document.getElementById("composite-plot-container");
            if (!wrapper || !container) return;
            if (state.wrapper !== wrapper || state.container !== container) {
                if (state.observer) state.observer.disconnect();
                state.wrapper = wrapper;
                state.container = container;
                state.observedWidth = null;
                if (state.observer) {
                    state.observer.observe(wrapper);
                    state.observer.observe(container);
                }
            }
            var rect = wrapper.getBoundingClientRect();
            if (!(rect.width > 0) || !wrapper.getClientRects().length) return;
            state.observedWidth = rect.width;
            var graph = wrapper.classList.contains("js-plotly-plot") ? wrapper :
                wrapper.querySelector(".js-plotly-plot");
            if (!graph || !graph._fullLayout) return;
            var layout = state.policy || {};
            var fixedWidth = Number(layout.width) > 0;
            var width = fixedWidth ? Number(layout.width) : rect.width;
            var height = Number(layout.height) > 0 ? Number(layout.height) : 450;
            // Explicit graph height lets its parent shrink after fewer rows.
            // No height or minimum is imposed on the heading/control container.
            wrapper.style.height = height + "px";
            if (state.busy) {
                state.pending = true;
                return;
            }
            var current = graph._fullLayout;
            var changed = Math.abs(current.width - width) > 0.5 ||
                Math.abs(current.height - height) > 0.5 ||
                Boolean(current.autosize) !== !fixedWidth;
            state.busy = true;
            // Plotly mutates gd.layout. Keep screen dimensions separate from
            // Dash's figure prop, which is also the PNG export source.
            if (changed) graph.layout = Object.assign({}, graph.layout);
            var update = changed ? window.Plotly.relayout(graph, {
                width: width, height: height, autosize: !fixedWidth
            }) : null;
            Promise.resolve(update).then(function() {
                if (redraw && state.active && graph.isConnected !== false) {
                    return window.Plotly.redraw(graph);
                }
            }).catch(function() {
                // A tab can unmount its graph while Plotly is finishing a draw.
            }).finally(function() {
                state.busy = false;
                if (state.pending) {
                    state.pending = false;
                    requestAnimationFrame(function() { state.measure(false); });
                }
            });
        };
        state.schedule = function() {
            state.cancel();
            if (!state.active) return;
            var attempts = [0, 80, 200, 400, 800];
            state.timers = attempts.map(function(delay, index) {
                return setTimeout(function() {
                    state.measure(index === attempts.length - 1);
                }, delay);
            });
        };
        if (window.ResizeObserver) {
            state.observer = new ResizeObserver(function() {
                if (!state.active || !state.wrapper) return;
                var width = state.wrapper.getBoundingClientRect().width;
                if (width > 0 && (state.observedWidth === null ||
                    Math.abs(width - state.observedWidth) > 0.5)) state.schedule();
            });
        }
        window.addEventListener("resize", state.schedule);
    }
    if (figureState) {
        var source = figureState.layout || {};
        // Dash/Plotly can remove top-level dimensions when a tab unmounts.
        // The assembler's immutable metadata preserves the same column policy.
        state.policy = Object.assign({}, (source.meta && source.meta.composite_dimensions) || source);
    }
    state.active = tabValue === "dashboard";
    if (!state.active && state.observer) {
        state.observer.disconnect();
        state.wrapper = null;
        state.container = null;
    }
    state.schedule();
    return window.dash_clientside.no_update;
}
"""


def register_layout_interaction_callbacks(app) -> None:
    """Register layout interaction callbacks (sidebar toggle and clientside UI updates)."""

    @app.callback(
        [Output("sidebar", "style"), Output("main-content", "style")],
        Input("sidebar-toggle", "n_clicks")
    )
    def toggle_sidebar(n_clicks: Optional[int]):
        if n_clicks is None:
            n_clicks = 0

        base_sidebar_style = {
            "width": "450px",
            "height": "100vh",
            "position": "fixed",
            "left": "0",
            "top": "0",
            "backgroundColor": "#f8f9fa",
            "borderRight": "1px solid #ddd",
            "boxShadow": "2px 0 5px rgba(0,0,0,0.1)",
            "zIndex": "1000",
            "transition": "transform 0.3s ease",
            "overflowY": "auto",
            "overflowX": "hidden",
        }

        base_main_style = {
            "marginLeft": "450px",
            "padding": "0",
            "transition": "margin-left 0.3s ease",
            "width": "calc(100% - 450px)",
            "boxSizing": "border-box",
        }

        if n_clicks % 2 == 1:
            base_sidebar_style["transform"] = "translateX(-100%)"
            base_main_style["marginLeft"] = "0"
            base_main_style["width"] = "100%"
        else:
            base_sidebar_style["transform"] = "translateX(0)"
            base_main_style["marginLeft"] = "450px"
            base_main_style["width"] = "calc(100% - 450px)"

        return base_sidebar_style, base_main_style

    clientside_callback(
        _COMPOSITE_RESIZE_JS,
        Output("composite-plot", "id"),
        [Input("main-tabs", "value"), Input("composite-plot", "figure")],
    )

    clientside_callback(
        """
        function(message) {
            const baseStyle = {
                "position": "fixed",
                "top": "60%",
                "left": "50%",
                "transform": "translateX(-50%)",
                "zIndex": "10001",
                "color": "#2c3e50",
                "fontSize": "18px",
                "fontWeight": "500",
                "textAlign": "center",
                "pointerEvents": "none"
            };

            if (!window.__ccvLoadingState) {
                window.__ccvLoadingState = {
                    lastMessage: "",
                    waitingAfterPlot: false
                };
            }
            const state = window.__ccvLoadingState;
            const show = (text) => [text, {...baseStyle, "display": "block"}];
            const hide = () => ["", {...baseStyle, "display": "none"}];

            if (message && message.trim() !== "") {
                state.lastMessage = message;
                state.waitingAfterPlot = false;
                return show(message);
            }

            if ((state.lastMessage || "").includes("Rendering dashboard plot")) {
                const graphWrapper = document.getElementById("composite-plot");
                const graphEl = graphWrapper && graphWrapper.querySelector(".js-plotly-plot");
                if (graphEl && typeof graphEl.on === "function") {
                    if (!state.waitingAfterPlot) {
                        state.waitingAfterPlot = true;
                        const onAfterPlot = function() {
                            const msgEl = document.getElementById("loading-message-display");
                            if (msgEl) {
                                msgEl.style.display = "none";
                                msgEl.textContent = "";
                            }
                            state.lastMessage = "";
                            state.waitingAfterPlot = false;
                            if (typeof graphEl.removeListener === "function") {
                                graphEl.removeListener("plotly_afterplot", onAfterPlot);
                            }
                        };
                        graphEl.on("plotly_afterplot", onAfterPlot);
                    }
                    return show("Rendering dashboard plot...");
                }
            }

            state.lastMessage = "";
            state.waitingAfterPlot = false;
            return hide();
        }
        """,
        [Output("loading-message-display", "children"),
         Output("loading-message-display", "style")],
        Input("loading-message-store", "data")
    )

    clientside_callback(
        """
        function(nClicks, selectedStudy, clusterView, figureState) {
            const domainItems = __COMPOSITE_EXPORT_DOMAIN_ITEMS__;
            const enrichmentColors = [
                "#440154", "#482878", "#3e4989", "#31688e", "#26828e",
                "#1f9e89", "#35b779", "#6ece58", "#b5de2b", "#fde725"
            ];
            const exportScale = 1;
            const exportTextScale = 2.5;
            const exportDimensionScale = 2.5;
            const maxExportPixels = 24000000;

            function cloneValue(value, fallbackValue) {
                if (value === null || value === undefined) {
                    return fallbackValue;
                }
                return JSON.parse(JSON.stringify(value));
            }

            function drawRoundedRect(ctx, x, y, width, height, radius, fillStyle, strokeStyle) {
                const r = Math.min(radius, width / 2, height / 2);
                ctx.beginPath();
                ctx.moveTo(x + r, y);
                ctx.lineTo(x + width - r, y);
                ctx.quadraticCurveTo(x + width, y, x + width, y + r);
                ctx.lineTo(x + width, y + height - r);
                ctx.quadraticCurveTo(x + width, y + height, x + width - r, y + height);
                ctx.lineTo(x + r, y + height);
                ctx.quadraticCurveTo(x, y + height, x, y + height - r);
                ctx.lineTo(x, y + r);
                ctx.quadraticCurveTo(x, y, x + r, y);
                ctx.closePath();
                if (fillStyle) {
                    ctx.fillStyle = fillStyle;
                    ctx.fill();
                }
                if (strokeStyle) {
                    ctx.strokeStyle = strokeStyle;
                    ctx.stroke();
                }
            }

            function loadImage(src) {
                return new Promise(function(resolve, reject) {
                    const img = new Image();
                    img.onload = function() { resolve(img); };
                    img.onerror = reject;
                    img.src = src;
                });
            }

            function downloadDataUrl(dataUrl, filename) {
                const link = document.createElement("a");
                link.href = dataUrl;
                link.download = filename + ".png";
                document.body.appendChild(link);
                link.click();
                document.body.removeChild(link);
            }

            function buildCompositeExportFigure(data, layout, width, height, renderedLayout) {
                const exportData = cloneValue(data, []);
                const exportLayout = cloneValue(layout, {});
                const baseMargin = Object.assign({l: 80, r: 40, t: 40, b: 40}, exportLayout.margin || {});
                const scaledWidth = Math.round(width * exportDimensionScale);
                const scaledHeight = Math.round(height * exportDimensionScale);

                function scaleFontSizes(target, parentKey) {
                    if (!target || typeof target !== "object") {
                        return;
                    }

                    if (Array.isArray(target)) {
                        target.forEach(function(item) {
                            scaleFontSizes(item, parentKey);
                        });
                        return;
                    }

                    Object.keys(target).forEach(function(key) {
                        const value = target[key];
                        const lowerKey = key.toLowerCase();

                        if (
                            lowerKey === "size" &&
                            typeof value === "number" &&
                            typeof parentKey === "string" &&
                            (parentKey === "font" || parentKey.endsWith("font"))
                        ) {
                            target[key] = value * exportTextScale;
                            return;
                        }

                        if (value && typeof value === "object") {
                            scaleFontSizes(value, lowerKey);
                        }
                    });
                }

                function scaleVisibleMarkerSizes(target) {
                    if (!target || typeof target !== "object") {
                        return;
                    }

                    if (Array.isArray(target)) {
                        target.forEach(function(item) {
                            scaleVisibleMarkerSizes(item);
                        });
                        return;
                    }

                    if (
                        target.marker &&
                        typeof target.marker === "object" &&
                        target.marker.opacity !== 0
                    ) {
                        if (typeof target.marker.size === "number") {
                            target.marker.size = target.marker.size * 2.0;
                        } else if (Array.isArray(target.marker.size)) {
                            target.marker.size = target.marker.size.map(function(sizeValue) {
                                return typeof sizeValue === "number" ? sizeValue * 2.0 : sizeValue;
                            });
                        }
                    }

                    Object.keys(target).forEach(function(key) {
                        const value = target[key];
                        if (value && typeof value === "object") {
                            scaleVisibleMarkerSizes(value);
                        }
                    });
                }

                function ensureAxisTickFonts(layoutObject) {
                    if (!layoutObject || typeof layoutObject !== "object") {
                        return;
                    }

                    Object.keys(layoutObject).forEach(function(key) {
                        const lowerKey = key.toLowerCase();
                        if (!lowerKey.startsWith("xaxis") && !lowerKey.startsWith("yaxis")) {
                            return;
                        }

                        const axis = layoutObject[key];
                        if (!axis || typeof axis !== "object") {
                            return;
                        }

                        if (lowerKey.startsWith("xaxis")) {
                            axis.tickfont = Object.assign({}, axis.tickfont || {}, {
                                size: 12 * exportTextScale
                            });
                            axis.automargin = true;
                            return;
                        }

                        if (axis.ticktext && Array.isArray(axis.ticktext) && axis.ticktext.length > 0) {
                            axis.tickfont = Object.assign({}, axis.tickfont || {}, {
                                size: 12 * exportTextScale
                            });
                            axis.automargin = true;
                        }
                    });
                }

                function copyAxisIfPresent(axisTarget, axisSource) {
                    if (!axisTarget || !axisSource) {
                        return;
                    }

                    const keysToCopy = [
                        "tickmode",
                        "tickvals",
                        "ticktext",
                        "tick0",
                        "dtick",
                        "nticks",
                        "range",
                        "tickformat",
                        "tickprefix",
                        "ticksuffix"
                    ];

                    keysToCopy.forEach(function(key) {
                        if (axisSource[key] !== undefined && axisSource[key] !== null) {
                            axisTarget[key] = cloneValue(axisSource[key], axisSource[key]);
                        }
                    });
                }

                function applyRenderedAxisState(layoutTarget, layoutSource) {
                    if (!layoutTarget || !layoutSource || typeof layoutSource !== "object") {
                        return;
                    }

                    Object.keys(layoutTarget).forEach(function(key) {
                        const lowerKey = key.toLowerCase();
                        if (!lowerKey.startsWith("xaxis") && !lowerKey.startsWith("yaxis")) {
                            return;
                        }

                        if (!layoutSource[key]) {
                            return;
                        }

                        copyAxisIfPresent(layoutTarget[key], layoutSource[key]);
                    });
                }

                exportLayout.width = scaledWidth;
                exportLayout.height = scaledHeight;
                exportLayout.margin = {
                    l: Math.round((baseMargin.l || 0) * exportDimensionScale * 1.5),
                    r: Math.round((baseMargin.r || 0) * exportDimensionScale),
                    t: Math.round((baseMargin.t || 0) * exportDimensionScale),
                    b: Math.round((baseMargin.b || 0) * exportDimensionScale),
                    pad: Math.round((baseMargin.pad || 0) * exportDimensionScale)
                };
                exportLayout.paper_bgcolor = exportLayout.paper_bgcolor || "white";
                exportLayout.plot_bgcolor = exportLayout.plot_bgcolor || "white";
                applyRenderedAxisState(exportLayout, renderedLayout);
                scaleFontSizes(exportLayout, "");
                scaleFontSizes(exportData, "");
                scaleVisibleMarkerSizes(exportData);
                ensureAxisTickFonts(exportLayout);
                return {
                    data: exportData,
                    layout: exportLayout
                };
            }

            function buildLegendLayout(ctx, width) {
                const outerPadding = 10 * exportTextScale;
                const cardPaddingX = 12 * exportTextScale;
                const cardPaddingY = 9 * exportTextScale;
                const cardWidth = Math.max(200, width - (outerPadding * 2));
                const innerLeft = outerPadding + cardPaddingX;
                const innerRight = outerPadding + cardWidth - cardPaddingX;
                const rowHeight = 24 * exportTextScale;
                const sectionGap = 20 * exportTextScale;
                const textGap = 6 * exportTextScale;
                const chipGap = 8 * exportTextScale;
                const ops = [];
                let cursorX = innerLeft;
                let cursorY = outerPadding + cardPaddingY + (8 * exportTextScale);

                function setFont(font) {
                    ctx.font = font;
                    ctx.textBaseline = "middle";
                }

                function measureText(text, font) {
                    setFont(font);
                    return ctx.measureText(text).width;
                }

                function wrapIfNeeded(itemWidth) {
                    if (cursorX > innerLeft && cursorX + itemWidth > innerRight) {
                        cursorX = innerLeft;
                        cursorY += rowHeight;
                    }
                }

                function addText(text, font, color, extraGap) {
                    const widthNeeded = measureText(text, font);
                    wrapIfNeeded(widthNeeded);
                    ops.push({type: "text", text: text, x: cursorX, y: cursorY, font: font, color: color});
                    cursorX += widthNeeded + (extraGap === undefined ? textGap : extraGap);
                }

                function addGradientBar() {
                    const barWidth = 48 * exportTextScale;
                    const barHeight = 10 * exportTextScale;
                    wrapIfNeeded(barWidth);
                    ops.push({
                        type: "gradient",
                        x: cursorX,
                        y: cursorY - (barHeight / 2),
                        width: barWidth,
                        height: barHeight
                    });
                    cursorX += barWidth + textGap;
                }

                function addStarLabel(starColor, label) {
                    const starFont = `${12 * exportTextScale}px "Times New Roman", serif`;
                    const labelFont = `${11 * exportTextScale}px "Times New Roman", serif`;
                    const totalWidth = measureText("*", starFont) + (3 * exportTextScale) + measureText(label, labelFont);
                    wrapIfNeeded(totalWidth);
                    ops.push({type: "text", text: "*", x: cursorX, y: cursorY, font: starFont, color: starColor});
                    cursorX += measureText("*", starFont) + (3 * exportTextScale);
                    ops.push({type: "text", text: label, x: cursorX, y: cursorY, font: labelFont, color: "#666"});
                    cursorX += measureText(label, labelFont) + (10 * exportTextScale);
                }

                function addDomainChip(item) {
                    const labelFont = `${11 * exportTextScale}px "Times New Roman", serif`;
                    const labelWidth = measureText(item.label, labelFont);
                    const chipWidth = (12 * exportTextScale) + (10 * exportTextScale) + (6 * exportTextScale) + labelWidth + (12 * exportTextScale);
                    const chipHeight = 20 * exportTextScale;
                    wrapIfNeeded(chipWidth);
                    ops.push({
                        type: "chip",
                        x: cursorX,
                        y: cursorY - (chipHeight / 2),
                        width: chipWidth,
                        height: chipHeight,
                        color: item.color,
                        label: item.label,
                        font: labelFont
                    });
                    cursorX += chipWidth + chipGap;
                }

                addText("Timing: median and interquartile range.", `${11 * exportTextScale}px serif`, "#555", sectionGap);
                addText("Filled: target. Open: comparison. Enrichment below.", `${11 * exportTextScale}px serif`, "#555", sectionGap);

                addText("Domains:", `600 ${12 * exportTextScale}px "Times New Roman", serif`, "#555", 8 * exportTextScale);
                domainItems.forEach(function(item) {
                    addDomainChip(item);
                });

                const cardHeight = (cursorY - outerPadding) + cardPaddingY + (10 * exportTextScale);
                return {
                    outerPadding: outerPadding,
                    cardWidth: cardWidth,
                    cardHeight: cardHeight,
                    ops: ops
                };
            }

            function drawLegend(ctx, width) {
                const layout = buildLegendLayout(ctx, width);
                drawRoundedRect(
                    ctx,
                    layout.outerPadding,
                    layout.outerPadding,
                    layout.cardWidth,
                    layout.cardHeight,
                    6,
                    "#f8f9fa",
                    "#e9ecef"
                );

                layout.ops.forEach(function(op) {
                    if (op.type === "text") {
                        ctx.font = op.font;
                        ctx.fillStyle = op.color;
                        ctx.textBaseline = "middle";
                        ctx.fillText(op.text, op.x, op.y);
                        return;
                    }

                    if (op.type === "gradient") {
                        const gradient = ctx.createLinearGradient(op.x, 0, op.x + op.width, 0);
                        enrichmentColors.forEach(function(color, index) {
                            const stop = enrichmentColors.length === 1 ? 0 : index / (enrichmentColors.length - 1);
                            gradient.addColorStop(stop, color);
                        });
                        ctx.fillStyle = gradient;
                        drawRoundedRect(ctx, op.x, op.y, op.width, op.height, 2, gradient, null);
                        return;
                    }

                    if (op.type === "chip") {
                        const chipInset = 8 * exportTextScale;
                        const swatchSize = 10 * exportTextScale;
                        drawRoundedRect(ctx, op.x, op.y, op.width, op.height, 10 * exportTextScale, "#ffffff", "#e2e6ea");
                        ctx.fillStyle = op.color;
                        ctx.strokeStyle = "rgba(0, 0, 0, 0.15)";
                        ctx.lineWidth = 1;
                        ctx.fillRect(op.x + chipInset, op.y + ((op.height - swatchSize) / 2), swatchSize, swatchSize);
                        ctx.strokeRect(op.x + chipInset, op.y + ((op.height - swatchSize) / 2), swatchSize, swatchSize);
                        ctx.font = op.font;
                        ctx.fillStyle = "#555";
                        ctx.textBaseline = "middle";
                        ctx.fillText(op.label, op.x + chipInset + swatchSize + (6 * exportTextScale), op.y + (op.height / 2));
                    }
                });

                return layout.cardHeight + (layout.outerPadding * 2);
            }

            function exportWithLegend(exportFigure, filename, fallbackElement) {
                const offscreen = document.createElement("div");
                offscreen.style.position = "fixed";
                offscreen.style.left = "-10000px";
                offscreen.style.top = "-10000px";
                offscreen.style.width = `${exportFigure.layout.width}px`;
                offscreen.style.height = `${exportFigure.layout.height}px`;
                document.body.appendChild(offscreen);

                return window.Plotly.newPlot(offscreen, exportFigure.data, exportFigure.layout, {
                    displayModeBar: false,
                    responsive: false,
                    staticPlot: true
                }).then(function() {
                    const measureCanvas = document.createElement("canvas");
                    const measureCtx = measureCanvas.getContext("2d");
                    const legendHeight = drawLegend(measureCtx, exportFigure.layout.width);
                    const totalHeight = legendHeight + exportFigure.layout.height;
                    const logicalPixelCount = exportFigure.layout.width * totalHeight;
                    const resolutionScale = logicalPixelCount > maxExportPixels
                        ? Math.sqrt(maxExportPixels / logicalPixelCount)
                        : 1;
                    const rasterWidth = Math.max(1, Math.round(exportFigure.layout.width * resolutionScale));
                    const rasterPlotHeight = Math.max(1, Math.round(exportFigure.layout.height * resolutionScale));
                    const rasterTotalHeight = Math.max(1, Math.round(totalHeight * resolutionScale));

                    return window.Plotly.toImage(offscreen, {
                        format: "png",
                        width: rasterWidth,
                        height: rasterPlotHeight
                    }).then(function(plotDataUrl) {
                        return {
                            plotDataUrl: plotDataUrl,
                            legendHeight: legendHeight,
                            totalHeight: totalHeight,
                            resolutionScale: resolutionScale,
                            rasterWidth: rasterWidth,
                            rasterTotalHeight: rasterTotalHeight
                        };
                    });
                }).then(function(exportState) {
                    const canvas = document.createElement("canvas");
                    canvas.width = exportState.rasterWidth;
                    canvas.height = exportState.rasterTotalHeight;

                    const ctx = canvas.getContext("2d");
                    ctx.scale(exportState.resolutionScale, exportState.resolutionScale);
                    ctx.fillStyle = "#ffffff";
                    ctx.fillRect(0, 0, exportFigure.layout.width, exportState.totalHeight);

                    const actualLegendHeight = drawLegend(ctx, exportFigure.layout.width);
                    return loadImage(exportState.plotDataUrl).then(function(plotImage) {
                        ctx.drawImage(
                            plotImage,
                            0,
                            actualLegendHeight,
                            exportFigure.layout.width,
                            exportFigure.layout.height
                        );
                        downloadDataUrl(canvas.toDataURL("image/png"), filename);
                    });
                }).catch(function(error) {
                    if (fallbackElement) {
                        const fallbackPixelCount = exportFigure.layout.width * exportFigure.layout.height;
                        const fallbackScale = fallbackPixelCount > maxExportPixels
                            ? Math.sqrt(maxExportPixels / fallbackPixelCount)
                            : 1;
                        return window.Plotly.downloadImage(fallbackElement, {
                            format: "png",
                            filename: filename,
                            width: Math.max(1, Math.round(exportFigure.layout.width * fallbackScale)),
                            height: Math.max(1, Math.round(exportFigure.layout.height * fallbackScale)),
                            scale: 1
                        });
                    }
                    throw error;
                }).finally(function() {
                    setTimeout(function() {
                        if (offscreen && offscreen.parentNode) {
                            offscreen.parentNode.removeChild(offscreen);
                        }
                    }, 150);
                });
            }

            if (!nClicks) {
                return window.dash_clientside.no_update;
            }

            let exportStudy = (selectedStudy || "study").toString();
            if (exportStudy.startsWith("_ccv_draft_")) {
                const sourceName = figureState && figureState.layout && figureState.layout.meta && figureState.layout.meta.study || "study";
                const slash = exportStudy.indexOf("/");
                exportStudy = sourceName + (slash >= 0 ? exportStudy.slice(slash) : "");
            }
            const safeStudy = exportStudy
                .toString()
                .replace(/[^a-zA-Z0-9_-]/g, "_");
            const safeCluster = (clusterView || "all")
                .toString()
                .replace(/[^a-zA-Z0-9_-]/g, "_");
            const timestamp = new Date().toISOString()
                .replace(/[:.-]/g, "")
                .replace("T", "_")
                .slice(0, 15);

            const filename = `${safeStudy}_composite_${safeCluster}_${timestamp}`;

            if (!window.Plotly) {
                return "plotly_missing";
            }

            const plotContainer = document.getElementById("composite-plot");
            let livePlotDiv = null;
            if (plotContainer) {
                // dcc.Graph id points to a wrapper; Plotly APIs need the inner
                // .js-plotly-plot node that holds the rendered figure.
                if (plotContainer.classList && plotContainer.classList.contains("js-plotly-plot")) {
                    livePlotDiv = plotContainer;
                } else {
                    livePlotDiv = plotContainer.querySelector(".js-plotly-plot");
                }
            }

            const hasFigureState = figureState && Array.isArray(figureState.data) && figureState.data.length > 0;
            if (hasFigureState) {
                const sourceLayout = figureState.layout || {};
                const dimensions = (sourceLayout.meta && sourceLayout.meta.composite_dimensions) || sourceLayout;
                const fallbackWidth = Math.max(
                    800,
                    Math.round(
                        dimensions.width ||
                        (livePlotDiv ? livePlotDiv.clientWidth : 0) ||
                        1200
                    )
                );
                const fallbackHeight = Math.max(
                    500,
                    Math.round(
                        dimensions.height ||
                        (livePlotDiv ? livePlotDiv.clientHeight : 0) ||
                        700
                    )
                );
                const exportFigure = buildCompositeExportFigure(
                    figureState.data,
                    figureState.layout || {},
                    fallbackWidth,
                    fallbackHeight,
                    livePlotDiv && livePlotDiv._fullLayout ? livePlotDiv._fullLayout : null
                );
                exportWithLegend(exportFigure, filename, livePlotDiv).catch(function() {
                    // no-op: status output remains filename for callback success
                });
                return filename;
            }

            const hasLiveFigure =
                livePlotDiv &&
                livePlotDiv.layout &&
                Array.isArray(livePlotDiv.data) &&
                livePlotDiv.data.length > 0;
            if (!hasLiveFigure) {
                return "plot_not_ready";
            }

            const fullLayout = livePlotDiv._fullLayout || livePlotDiv.layout || {};
            const width = Math.max(800, Math.round(fullLayout.width || livePlotDiv.clientWidth || 1200));
            const height = Math.max(500, Math.round(fullLayout.height || livePlotDiv.clientHeight || 700));
            const exportFigure = buildCompositeExportFigure(
                livePlotDiv.data,
                livePlotDiv.layout || fullLayout,
                width,
                height,
                fullLayout
            );
            exportWithLegend(exportFigure, filename, livePlotDiv);
            return filename;
        }
        """
        .replace("__COMPOSITE_EXPORT_DOMAIN_ITEMS__", _COMPOSITE_EXPORT_DOMAIN_ITEMS_JSON),
        Output("composite-image-download-status", "children"),
        Input("download-composite-png-btn", "n_clicks"),
        State("selected-study-store", "data"),
        State("cluster-view-store", "data"),
        State("composite-plot", "figure"),
        prevent_initial_call=True
    )
