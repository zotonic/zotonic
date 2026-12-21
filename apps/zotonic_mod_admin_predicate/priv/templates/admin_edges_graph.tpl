{% extends "admin_base_responsive.tpl" %}

{% block title %}{_ Page connections graph _}{% endblock %}

{% block head_extra %}
    {% lib "lib/css/admin-graph.css" %}
{% endblock %}

{% block content_title %}
    {% if m.rsc[q.id].id as id %}
        <header class="graph-header">
            <div class="graph-heading">
                <a class="graph-back" data-onclick-topic="model/location/post/redirect/back"
                   href="{% url admin %}" aria-label="{_ Back _}" title="{_ Back _}">
                    <span class="fa fa-arrow-left" aria-hidden="true"></span>
                </a>
                <span class="graph-category">{{ id.category_id.title }}</span>
                <span class="graph-id">/ &nbsp;#{{ id }}</span>
                {% with id.title|default:id.short_title|default:_"Untitled" as page_title %}
                    <h2 title="{{ page_title|escape_check }}">{{ page_title }}</h2>
                {% endwith %}
                <a class="btn btn-default" href="{% url admin_edit_rsc id=id %}">
                    <span class="fa fa-pencil" aria-hidden="true"></span> {_ Edit _}
                </a>
            </div>
            <div class="graph-toolbar">
                <span class="graph-current"><span class="fa fa-share-alt" aria-hidden="true"></span> {_ Graph _}</span>
                <button type="button" id="step-back" title="{_ Hide previously added pages and connections. _}">
                    <span class="fa fa-undo" aria-hidden="true"></span> <span class="graph-tool-label">{_ Step back _}</span>
                </button>
                <button type="button" id="toggle-path-only" aria-pressed="false" title="{_ Hide or show pages that are not on the path from the start page. _}">
                    <span class="fa fa-long-arrow-right" aria-hidden="true"></span> <span class="graph-tool-label">{_ Path _}</span>
                </button>
                <button type="button" id="filter-predicates" title="{_ Hide or show connections. _}">
                    <span class="fa fa-filter" aria-hidden="true"></span> <span class="graph-tool-label">{_ Filter _}</span>
                </button>
                <button type="button" id="re-layout" title="{_ Rearrange the graph at the current zoom level. _}">
                    <span class="fa fa-random" aria-hidden="true"></span> <span class="graph-tool-label">{_ Re-layout _}</span>
                </button>
                <div class="graph-zoom">
                    <button type="button" id="zoom-out" aria-label="{_ Zoom Out _}" title="{_ Zoom Out _}">
                        <span class="fa fa-minus" aria-hidden="true"></span>
                    </button>
                    <button type="button" id="zoom-in" aria-label="{_ Zoom In _}" title="{_ Zoom In _}">
                        <span class="fa fa-plus" aria-hidden="true"></span>
                    </button>
                </div>
            </div>
        </header>
    {% else %}
        <p class="alert alert-warning">
            {_ No such page or page not visible. _}
            <a class="btn btn-default btn-xs" data-onclick-topic="model/location/post/redirect/back" href="{% url admin %}">
                &lt; {_ Back _}
            </a>
        </p>
    {% endif %}
{% endblock %}


{% block content %}
    {% if m.rsc[q.id].id as id %}
        <div class="graph-container">
            <div id="graph" class="graph-viewer" aria-label="{_ Page connections graph _}"></div>
            <div class="graph-warning" id="graph-warning" hidden>
                <span role="status" aria-live="polite">{_ This page has too many connections to display all at once. Only the first 300 incoming or outgoing connections are shown. _}</span>
                <button type="button" class="btn btn-default" id="graph-warning-back">{_ Step back _}</button>
                <button type="button" class="btn btn-default" id="graph-warning-dismiss" aria-label="{_ Dismiss _}">×</button>
            </div>
            <div id="active-resource" class="graph-active-resource" style="display: none"></div>
        </div>

        {% javascript %}
            // Set a limit for the number of edges to fetch in each request to prevent
            // overwhelming the graph with too much data at once.
            // The limit is separately applied to the list of incoming and outgoing
            // edges, so the total number of edges connected to a node could be up
            // to twice this limit.
            const EDGES_LIMIT = 300;

            cotonic.broker.call("model/sessionStorage/get/admin-graph-hidden-predicates")
                .then((m) => {
                    let hiddenPredicates = [];

                    if (Array.isArray(m.payload)) {
                        hiddenPredicates = m.payload
                            .map((predicateId) => Number(predicateId))
                            .filter((predicateId) => Number.isFinite(predicateId));
                    }
                    document.getElementById('filter-predicates').classList.toggle("is-active", hiddenPredicates.length > 0);

                    cotonic.broker
                        .call("bridge/origin/model/edge/get/graph", {
                                ids: [ {{ id }} ],
                                suppress_predicates: hiddenPredicates,
                                limit: EDGES_LIMIT,
                                unescape: true
                        }).then(
                            (m) => {
                                ResourceGraph.setGraph({
                                    nodes: m.payload.result.nodes,
                                    edges: m.payload.result.edges,
                                    startNodeId: {{ id }},
                                    hiddenPredicates: hiddenPredicates,
                                    hiddenCategories: [],
                                    setActiveToStart: true,
                                    useWorker: true
                                  });
                            }
                        )
                });

            window.addEventListener("resource:needs-edges", (e) => {
                const fromNodeId = e.detail.id;
                const hiddenPredicates = ResourceGraph.getHiddenPredicates();
                cotonic.broker
                    .call("bridge/origin/model/edge/get/graph", {
                        ids: [ fromNodeId ],
                        suppress_predicates: hiddenPredicates,
                        limit: EDGES_LIMIT,
                        unescape: true
                    }).then(
                        (m) => {
                            ResourceGraph.applyIncrementalUpdate({
                                nodes: m.payload.result.nodes,
                                edges: m.payload.result.edges,
                                isTruncated: m.payload.result.is_truncated,
                                nearResourceId: fromNodeId
                            });
                        }
                    );
            });

            window.addEventListener("resource:active-change", (e) => {
                let showDetails = true;
                const infoPanelDetails = document.querySelector("#active-resource details");
                if (infoPanelDetails) {
                    showDetails = infoPanelDetails.open;
                }
                z_event("show-active-resource", {
                    id: e.detail.id,
                    path: e.detail.path,
                    path_nodes: e.detail.pathNodes,
                    show_details: showDetails
                })
            });

            document.getElementById('filter-predicates').addEventListener("click", () => {
                const hiddenPredicates = ResourceGraph.getHiddenPredicates();
                z_event("filter-predicates-dialog", { hidden_predicates: hiddenPredicates });
            });
        {% endjavascript %}

        {% wire name="show-active-resource"
                action={update target="graph-active-resource-detail"
                               content="
                                    <span class='text-muted'>
                                        <img src='/img/loading.gif' height='16'>
                                        {_ Loading... _}
                                    </span>"
                }
                action={fade_in target="active-resource"}
                action={update target="active-resource" template="_admin_graph_resource.tpl"}
        %}

        {% wire name="filter-predicates-dialog"
                action={dialog_open template="_admin_graph_filter_predicates.tpl" title=_"Filter page connections"}
        %}
    {% endif %}
{% endblock %}

{% block js_extra %}
    {% comment %}
    <script src="https://cdn.jsdelivr.net/npm/graphology@0.26.0/dist/graphology.umd.min.js"></script>
    <script src="https://cdn.jsdelivr.net/npm/sigma@3.0.2/dist/sigma.min.js"></script>
    {% endcomment %}

    {% lib "lib/js/graphology.umd.min.js" %}
    {% lib "lib/js/sigma.min.js" %}
    {% lib "lib/js/admin-graph.js" %}
{% endblock %}
