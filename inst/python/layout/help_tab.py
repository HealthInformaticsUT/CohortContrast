"""Help tab content for ContrastViewer."""

from dash import html

def build_help_tab_content() -> html.Div:
    """Build the Help tab content covering all interface functionality."""
    section_style = {
        "backgroundColor": "#ffffff",
        "border": "1px solid #e3e7eb",
        "borderRadius": "8px",
        "padding": "16px",
        "marginBottom": "14px"
    }

    table_header_style = {
        "textAlign": "left",
        "padding": "8px 10px",
        "borderBottom": "1px solid #d8dde3",
        "fontWeight": "600",
        "backgroundColor": "#f6f8fa"
    }
    table_cell_style = {
        "verticalAlign": "top",
        "padding": "8px 10px",
        "borderBottom": "1px solid #edf1f5"
    }

    return html.Div([
        html.H3("Help and Methods Guide", style={"color": "#2c3e50", "fontWeight": "700", "marginBottom": "8px"}),
        html.P(
            "This guide documents the full interface workflow for reproducible cohort contrast analysis. "
            "It is written for technical and research users who require explicit interpretation of controls, tabs, and outputs.",
            style={"color": "#4b5563", "fontSize": "14px", "marginBottom": "16px"}
        ),

        html.Div([
            html.H4("Recommended Workflow", style={"color": "#2c3e50", "fontWeight": "600", "marginBottom": "10px"}),
            html.Ol([
                html.Li("Select a study in the Studies panel and confirm the data mode badge (Patient Level Data or Summary Mode)."),
                html.Li("Set inclusion criteria in Filters, then select Apply Filters to refresh active concepts."),
                html.Li("Inspect the Dashboard composite plot and table to confirm concept relevance and statistical direction."),
                html.Li("Optionally adjust clustering controls and use Recluster when operating in patient mode."),
                html.Li("Use Trajectories to inspect ordering changes across groups and identify unstable concepts."),
                html.Li("Use Overlap to assess pairwise concept co-occurrence structure."),
                html.Li("Use Demographics to compare cohort and cluster composition by age and sex."),
                html.Li("Use Mappings to audit source-to-mapped concept correspondence and mapping types.")
            ], style={"marginBottom": "0", "paddingLeft": "20px", "lineHeight": "1.55"})
        ], style=section_style),

        html.Div([
            html.H4("Global Interface Elements", style={"color": "#2c3e50", "fontWeight": "600", "marginBottom": "10px"}),
            html.Table([
                html.Thead(html.Tr([
                    html.Th("Component", style=table_header_style),
                    html.Th("Function", style=table_header_style),
                    html.Th("Operational Note", style=table_header_style),
                ])),
                html.Tbody([
                    html.Tr([
                        html.Td("Studies + Search studies...", style=table_cell_style),
                        html.Td("Selects the study context and filters visible studies by name.", style=table_cell_style),
                        html.Td("All tabs and plots are scoped to the selected study.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Comparison", style=table_cell_style),
                        html.Td("Selects a named comparator for the current study.", style=table_cell_style),
                        html.Td("Available saved comparisons can be viewed separately in patient and summary modes.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Cluster view (Dashboard / Trajectories)", style=table_cell_style),
                        html.Td("Selects All or one cluster for those two tabs.", style=table_cell_style),
                        html.Td("The control persists above the tabs; changing the study, comparison or occurrence resets its context.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Sidebar toggle", style=table_cell_style),
                        html.Td("Collapses or expands the left navigation and filter panel.", style=table_cell_style),
                        html.Td("Use to maximise horizontal space for wide plots and tables.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Data mode badge", style=table_cell_style),
                        html.Td("Displays whether the study is loaded in summary mode or patient mode.", style=table_cell_style),
                        html.Td("Some controls (for example reclustering scope) are constrained in summary mode.", style=table_cell_style),
                    ]),
                ]),
            ], style={"width": "100%", "borderCollapse": "collapse", "fontSize": "13px"})
        ], style=section_style),

        html.Div([
            html.H4("Filters Panel Reference", style={"color": "#2c3e50", "fontWeight": "600", "marginBottom": "10px"}),
            html.Table([
                html.Thead(html.Tr([
                    html.Th("Control", style=table_header_style),
                    html.Th("Purpose", style=table_header_style),
                    html.Th("Interpretation", style=table_header_style),
                ])),
                html.Tbody([
                    html.Tr([
                        html.Td("Apply Filters", style=table_cell_style),
                        html.Td("Applies all sidebar thresholds to concept activation.", style=table_cell_style),
                        html.Td("This is the primary commit action for filter changes.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Apply Table Selection", style=table_cell_style),
                        html.Td("Commits manual row visibility edits from the Dashboard table.", style=table_cell_style),
                        html.Td("Edits are applied only when you click this button; sidebar thresholds are not reapplied.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Apply Filters to Selection", style=table_cell_style),
                        html.Td("Intersects checked rows with the current sidebar criteria.", style=table_cell_style),
                        html.Td("Unlike Apply Filters, it cannot add an unchecked concept.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Select all filtered rows / Deselect all filtered rows", style=table_cell_style),
                        html.Td("Edits Show checks for every grid-filter match, including other pages.", style=table_cell_style),
                        html.Td("Nonmatching checks are preserved. Apply Table Selection commits these edits.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Occurrences", style=table_cell_style),
                        html.Td("Selects all retained occurrences or one numbered occurrence per patient.", style=table_cell_style),
                        html.Td("Applies to the analysis, tables, plots and exports within the extracted study window. Ordinal Progression still compares all available ranks.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Heritage Types", style=table_cell_style),
                        html.Td("Limits analysis to selected domain families.", style=table_cell_style),
                        html.Td("Unchecked heritage domains are excluded from downstream tabs.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Target Prevalence (%)", style=table_cell_style),
                        html.Td("Filters concepts by prevalence in the target cohort.", style=table_cell_style),
                        html.Td("Higher lower-bound values increase specificity.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Prevalence Difference Ratio", style=table_cell_style),
                        html.Td("Filters concepts by target-versus-control contrast magnitude.", style=table_cell_style),
                        html.Td("Higher thresholds prioritise stronger differential signals.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Show ordinal data rows...", style=table_cell_style),
                        html.Td("Shows or hides ordinal occurrences linked to active main concepts.", style=table_cell_style),
                        html.Td("Adds numbered subrows only in the all-occurrences analysis; a numbered study view remains that occurrence only.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Cluster Prevalence (%)", style=table_cell_style),
                        html.Td("Applies a minimum prevalence threshold within the selected cluster.", style=table_cell_style),
                        html.Td("Active only when a specific cluster view is selected, not All.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Top N Concepts by SD", style=table_cell_style),
                        html.Td("Retains concepts with highest prevalence variability across clusters.", style=table_cell_style),
                        html.Td("Set to 0 to disable this restriction.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Export Active Concepts (TSV)", style=table_cell_style),
                        html.Td("Downloads the currently active dashboard concepts with composite and per-cluster metrics.", style=table_cell_style),
                        html.Td("Exports only rows that are active (shown) at click time.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Divergence Cluster Scope", style=table_cell_style),
                        html.Td("Selects which clusters are used for SD-based divergence ranking.", style=table_cell_style),
                        html.Td("Leave empty for all clusters; pick 2+ clusters (for example C1 and C4) to scope divergence.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Clusters / Clustering scope / Recluster", style=table_cell_style),
                        html.Td("Controls cluster count and cohort partition strategy.", style=table_cell_style),
                        html.Td("Reclustering is intended for patient mode; summary mode uses pre-computed artefacts.", style=table_cell_style),
                    ]),
                ]),
            ], style={"width": "100%", "borderCollapse": "collapse", "fontSize": "13px"})
        ], style=section_style),

        html.Div([
            html.H4("Composite Plot Interpretation", style={"color": "#2c3e50", "fontWeight": "600", "marginBottom": "10px"}),
            html.Ul([
                html.Li([
                    html.Strong("Event occurrence panel: "),
                    "Read the time axis relative to its labelled day 0. For example, an event one day before diagnosis is day -1 if diagnosis is day 0, but day 89 if day 0 is the start of a 90-day pre-diagnosis window. "
                    "Use the plot's Day 0 = ... label when present. An older study without a recorded origin requires its extraction settings; this guide cannot establish that origin."
                ]),
                html.Li([
                    html.Strong("Prevalence and enrichment: "),
                    "Filled points show target-cohort prevalence and open points show comparison-cohort prevalence. The number below each pair is the enrichment ratio. A selected cluster adds a diamond; hover shows its prevalence and enrichment against the same comparator. Zero, infinity and unavailable estimates remain distinct, and small positive ratios are not rounded to zero. Prevalence labels are rounded, while hover values retain their precision."
                ]),
                html.Li([
                    html.Strong("Patient clusters: "),
                    "The printed percentage is absolute cluster prevalence; color shows the difference from overall target prevalence, blue below and orange above. Hover shows both prevalences and their percentage-point difference: 30% versus 20% is +10 percentage points. "
                    "Median occurrence count and timing appear when available, with extra details on hover in narrow cells. Frequency is the median number of distinct retained event times among concept-positive patients with known timing; it excludes patients without the concept. Missing or withheld detail is NA, not zero. Numbered rows use their own occurrence and timing uses the current time origin. Whole percentages are display rounding, so 0% can represent a small nonzero value."
                ]),
                html.Li([
                    html.Strong("Optional Age and Male % columns: "),
                    "Show concept-level means or proportions and available 95% confidence intervals. Dotted reference lines mark the corresponding target-cohort means."
                ]),
                html.Li([
                    html.Strong("Merged concepts: "),
                    "A [merged] label means at least two distinct recorded source concept IDs map to that row in the same domain and abstraction level. Hover retains the source mapping details; a one-to-one mapping is not a merge."
                ]),
                html.Li([
                    html.Strong("Downloads and row count: "),
                    "The count below the composite reports plotted concept rows, including displayed ordinal rows. Export Active Concepts (TSV) downloads active rows and metrics; the PNG download retains the displayed columns, ordering and legend."
                ]),
                html.Li([
                    html.Strong("Domain colors: "),
                    "Identify the OMOP/domain family for each concept, matching the Domains legend."
                ]),
                html.Li([
                    html.Strong("Cluster overlay: "),
                    "When a cluster is selected, overlays the selected cluster distribution against the overall/background distribution."
                ]),
            ], style={"paddingLeft": "20px", "lineHeight": "1.6", "marginBottom": "0"})
        ], style=section_style),

        html.Div([
            html.H4("Button Actions and Override Rules", style={"color": "#2c3e50", "fontWeight": "600", "marginBottom": "10px"}),
            html.P(
                "The following precedence rules define how button actions interact. This section is normative for current interface behaviour.",
                style={"color": "#4b5563", "fontSize": "13px", "marginBottom": "10px"}
            ),
            html.Table([
                html.Thead(html.Tr([
                    html.Th("Button", style=table_header_style),
                    html.Th("What it does", style=table_header_style),
                    html.Th("What it overrides", style=table_header_style),
                    html.Th("Important constraints", style=table_header_style),
                ])),
                html.Tbody([
                    html.Tr([
                        html.Td("Apply Filters", style=table_cell_style),
                        html.Td(
                            "Recomputes which concepts are shown based on sidebar thresholds and heritage selection, then reapplies ordinal visibility rules.",
                            style=table_cell_style
                        ),
                        html.Td(
                            "Overrides manual checkbox edits currently shown in the table because visibility is recalculated from filter criteria.",
                            style=table_cell_style
                        ),
                        html.Td(
                            "In summary mode, it also triggers loading of pre-computed clustering for the selected cluster count. "
                            "In patient mode, it does not perform live reclustering.",
                            style=table_cell_style
                        ),
                    ]),
                    html.Tr([
                        html.Td("Apply Table Selection", style=table_cell_style),
                        html.Td(
                            "Commits the current Dashboard table checkbox state as the active visibility state.",
                            style=table_cell_style
                        ),
                        html.Td(
                            "Overrides previous stored selection state for the current study.",
                            style=table_cell_style
                        ),
                        html.Td(
                            "Keeps the exact checkbox selection without reapplying sidebar thresholds, Top N or cluster-prevalence limits. "
                            "Ordinal subrows are plotted with their selected parent; selecting a parent does not auto-select its subrows.",
                            style=table_cell_style
                        ),
                    ]),
                    html.Tr([
                        html.Td("Apply Filters to Selection", style=table_cell_style),
                        html.Td("Applies sidebar criteria only within the checked rows of the current occurrence view.", style=table_cell_style),
                        html.Td("Can remove selected rows but cannot add unchecked rows.", style=table_cell_style),
                        html.Td("For two checked concepts where one fails a raised threshold, Apply Table Selection keeps both; this button keeps only the passing one.", style=table_cell_style),
                    ]),
                    html.Tr([
                        html.Td("Recluster", style=table_cell_style),
                        html.Td(
                            "Runs clustering update using the current cluster count and clustering scope.",
                            style=table_cell_style
                        ),
                        html.Td(
                            "Overrides previously stored clustering results (cluster assignments/summary matrix) for the active study context.",
                            style=table_cell_style
                        ),
                        html.Td(
                            "In patient mode, reclustering runs only on this button click. "
                            "In summary mode, this button is disabled; clustering changes are applied via Apply Filters using pre-computed clustering artefacts.",
                            style=table_cell_style
                        ),
                    ]),
                ]),
            ], style={"width": "100%", "borderCollapse": "collapse", "fontSize": "13px"}),
            html.Div([
                html.P(
                    "Practical precedence:",
                    style={"fontWeight": "600", "marginTop": "12px", "marginBottom": "6px", "color": "#2c3e50"}
                ),
                html.Ul([
                    html.Li("Apply Filters after manual table edits will replace those edits with filter-derived visibility."),
                    html.Li("Editing individual or filtered bulk checks does not update the Dashboard composite until applied. Grid text filters alone do not change Show checks."),
                    html.Li("Apply Table Selection keeps the checked rows exactly; Apply Filters to Selection narrows them using the sidebar criteria."),
                    html.Li("Cluster-count changes alone do not re-run clustering; use Recluster (patient mode) or Apply Filters (summary mode)."),
                    html.Li("When clustering scope is Active concepts only, reclustering uses only rows currently shown in the Dashboard table."),
                ], style={"paddingLeft": "20px", "lineHeight": "1.55", "marginBottom": "0"})
            ])
        ], style=section_style),

        html.Div([
            html.H4("Tab-by-Tab Functionality", style={"color": "#2c3e50", "fontWeight": "600", "marginBottom": "10px"}),
            html.Ul([
                html.Li([
                    html.Strong("Dashboard: "),
                    "Primary analytic workspace combining the composite plot with a feature table. "
                    "Use cluster view selectors and the Show column to choose concepts. Cluster cells show prevalence, coloured blue below and orange above target-cohort prevalence. Age and sex summaries are available in Demographics."
                ]),
                html.Li([
                    html.Strong("Trajectories: "),
                    "Compares concept ordering shifts against overall ordering, retaining separate rows for each domain, abstraction level and occurrence even when concept IDs match. "
                    "Row-order modes (Overall order, Top movers, Most stable) support stability-focused interpretation."
                ]),
                html.Li([
                    html.Strong("Overlap: "),
                    "The upper heatmap triangle shows phi correlation, the lower triangle shows the overlap coefficient (patients with both concepts divided by the smaller concept's patient count), and the diagonal shows prevalence in the selected group. "
                    "An overlap coefficient of 1 means every patient with the less common concept also had the other concept. It does not mean the two concepts were equally common. "
                    "The table and lower-triangle hover show Co-occur (n) and Smaller concept (n); unavailable or withheld values are NA. Hover on the diagonal for patient counts when permitted. "
                    "Click a cell to follow the row's concept across both its row and its corresponding column. Selection follows concept identity through reordering and clears if the concept leaves the view. A new click replaces it. "
                    "Use group selection for overall or cluster-specific values. Pair sorting starts by absolute phi correlation. The clustering concept limit does not restrict new Overlap exports. Diagonals cover all retained rows. Pair coverage defaults to 500 rows, with main rows first; configure overlapConceptLimit and overlapOccurrences when calling precomputeSummary in R. Inf removes the limit. Explicit occurrence requests include main rows plus the chosen available ranks and fail if the limit is too small. A Not computed in saved summary value can identify an unrequested row or a pair outside saved coverage; it is distinct from a withheld statistic. Re-export from patient data to change coverage."
                ]),
                html.Li([
                    html.Strong("Demographics: "),
                    "Provides age and sex distributions and, in summary mode, extended cluster and concept-level demographic diagnostics, including ordinal progression panels."
                ]),
                html.Li([
                    html.Strong("Mappings: "),
                    "Patient-level studies can merge selected concepts within one domain and abstraction level. Each merge uses the R mapping pipeline to refresh every comparator and occurrence view in a private session draft. The original study is unchanged. Use Save Study State Copy with a new folder to keep the complete mapped study before closing the viewer. Summary mode remains read-only because aggregate counts cannot reconstruct patient unions. The matching R backend must be available; otherwise the controls explain why merging is unavailable."
                ]),
                html.Li([
                    html.Strong("Help: "),
                    "This reference tab."
                ]),
            ], style={"paddingLeft": "20px", "lineHeight": "1.6", "marginBottom": "0"})
        ], style=section_style),

    ], style={"padding": "20px", "maxWidth": "1200px"})
