# fit_community_literatures.py
# Single test fit of the nested degree-corrected blockmodel on the community
# network, with the inputs agreed on 17 December 2026.
#
# Jonathan H. Morgan and Sarah Delmar
# 17 December 2026
#
# Run, from the repository root:
#     /opt/gt-env/bin/python python_env/fit_community_literatures.py \
#         --nodes data/literatures/alpha1.00_g120_e14/community_nodes.csv \
#         --edges data/literatures/alpha1.00_g120_e14/community_edges.csv \
#         --out   data/literatures_community/alpha1.00_g120_e14_test
#
# What this fits. Nodes are the communities of the primary specification that
# hold at least five caffeine articles. A directed edge runs from community a
# to community b when articles of a cite works of b. A community's citations
# to itself are dropped, and a community left without any tie is not fitted.
#
# Three treatments of the citation count are fitted from the same seed:
#     asinh    one edge per pair; asinh(count) as a real-valued edge covariate
#     binary   one edge per pair; no covariate
#     count    one edge per pair; the raw count as a discrete edge covariate
# The first is the agreed treatment. The other two are comparisons.
#
# Purpose. Step 2 of the plan: one run on the current Leiden solution, to find
# major problems in the estimation strategy before the communities are
# regenerated. Nothing here is a result. One seed does not identify the
# literatures (specification, section 11).
#
# Description lengths are comparable between the levels of one treatment.
# They are not comparable between treatments, which describe different data.
#
# Output, in --out:
#     community_literatures_<treatment>.csv   one row per fitted community
#     level_summary.csv                       one row per treatment and level
#     temporal_organization.csv               one row per treatment, level,
#                                             and literature
#     input_summary.csv                       what was kept and what was dropped
#     run_info.csv                            versions, seed, timings, outcome

import argparse
import csv
import math
import os
import sys
import time

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

try:
    import graph_tool.all as gt
except ModuleNotFoundError:
    sys.stderr.write(
        "\ngraph_tool is not importable from this interpreter.\n"
        "  running:  %s\n  need:     /opt/gt-env/bin/python\n\n"
        % sys.executable)
    raise SystemExit(1)

from fit_literatures import strict, chain_levels

TREATMENTS = ("asinh", "binary", "count")


# Read a CSV Table
def read_rows(path):
    """
    Args:
        path (str): path to a CSV file with a header row
    Returns:
        list: one dict per row, values as strings
    Notes:
        csv and not pandas, because the graph-tool environment is a bare
        conda prefix.
    """

    # Validation
    if not os.path.isfile(path):
        raise ValueError("no such file: %s" % path)

    # Read
    with open(path, "rt", newline="") as handle:
        return list(csv.DictReader(handle))


# Relabel a Partition to 0..B-1
def contiguous(labels):
    """
    Args:
        labels (array-like): one group label per vertex
    Returns:
        np.ndarray: int32 labels running from 0 to B-1
    Notes:
        graph-tool counts blocks by label range, so gaps inflate B.
    """

    # Relabel
    _, index = np.unique(np.asarray(labels), return_inverse=True)
    return index.astype(np.int32)


# Select Communities and Ties
def select_inputs(nodes, edges, min_articles):
    """
    Args:
        nodes (list): rows of community_nodes.csv
        edges (list): rows of community_edges.csv
        min_articles (int): fewest caffeine articles a fitted community holds
    Returns:
        dict: {"kept": list of node rows, "pairs": list of (i, j, count),
               "summary": list of (item, value)}
    Notes:
        Order of operations: size floor, then self-loops, then communities
        left with no tie. i and j index into "kept". Rows that name the same
        ordered pair twice are summed.
    """

    # Validation
    if min_articles < 1:
        raise ValueError("min_articles must be at least 1")
    for column in ("community_key", "era", "n_source"):
        if column not in nodes[0]:
            raise ValueError("community_nodes.csv lacks column %s" % column)

    # Size floor
    large = {row["community_key"] for row in nodes
             if int(float(row["n_source"])) >= min_articles}

    # Tally ties, setting self-loops and small communities aside
    total = 0
    self_weight = 0
    small_weight = 0
    tally = {}
    for row in edges:
        source = row["community_i"]
        target = row["community_j"]
        count = int(float(row["weight"]))
        total += count
        if source == target:
            self_weight += count
            continue
        if source not in large or target not in large:
            small_weight += count
            continue
        tally[(source, target)] = tally.get((source, target), 0) + count

    # Communities left without a tie
    touched = set()
    for source, target in tally:
        touched.add(source)
        touched.add(target)
    kept = [row for row in nodes if row["community_key"] in touched]
    index = {row["community_key"]: position
             for position, row in enumerate(kept)}
    pairs = [(index[source], index[target], count)
             for (source, target), count in sorted(tally.items())]

    # Direction of the kept citations
    era = [int(float(row["era"])) for row in kept]
    backward = sum(c for i, j, c in pairs if era[i] > era[j])
    same_era = sum(c for i, j, c in pairs if era[i] == era[j])
    forward = sum(c for i, j, c in pairs if era[i] < era[j])
    articles_all = sum(int(float(row["n_source"])) for row in nodes)
    articles_kept = sum(int(float(row["n_source"])) for row in kept)

    # Assembling Result
    summary = [
        ("min_articles", min_articles),
        ("communities_in_file", len(nodes)),
        ("communities_at_or_above_floor", len(large)),
        ("communities_above_floor_without_tie", len(large) - len(kept)),
        ("communities_fitted", len(kept)),
        ("caffeine_articles_in_file", articles_all),
        ("caffeine_articles_fitted", articles_kept),
        ("citations_in_file", total),
        ("citations_self_loop_dropped", self_weight),
        ("citations_small_community_dropped", small_weight),
        ("citations_fitted", sum(c for _, _, c in pairs)),
        ("ordered_pairs_fitted", len(pairs)),
        ("citations_backward", backward),
        ("citations_same_era", same_era),
        ("citations_forward", forward),
        ("largest_pair_count", max(c for _, _, c in pairs)),
    ]
    return {"kept": kept, "pairs": pairs, "summary": summary}


# Build the Graph and the Model Arguments for One Treatment
def build_treatment(n_vertices, pairs, treatment):
    """
    Args:
        n_vertices (int): number of fitted communities
        pairs (list): (i, j, count) for each ordered pair
        treatment (str): "asinh", "binary", or "count"
    Returns:
        tuple: (gt.Graph, base-state class, dict of base-state arguments)
    Notes:
        Every treatment has one edge per ordered pair. The treatments differ
        only in the covariate the edge carries. In graph-tool 3.9 edge
        covariates belong to WeightedBlockState, under the names rec and
        rec_types; BlockState does not accept them.
    """

    # Validation
    if treatment not in TREATMENTS:
        raise ValueError("unknown treatment: %s" % treatment)

    # Graph
    g = gt.Graph(directed=True)
    g.add_vertex(n_vertices)
    g.add_edge_list([(i, j) for i, j, _ in pairs])
    counts = np.asarray([c for _, _, c in pairs], dtype=float)
    base_state = gt.BlockState
    base_args = dict(deg_corr=True)

    # Covariate
    if treatment == "asinh":
        covariate = g.new_edge_property("double")
        covariate.a = np.arcsinh(counts)
        base_state = gt.WeightedBlockState
        base_args.update(rec=[covariate], rec_types=["real-normal"])
    elif treatment == "count":
        covariate = g.new_edge_property("int32_t")
        covariate.a = counts.astype(np.int32)
        base_state = gt.WeightedBlockState
        base_args.update(rec=[covariate], rec_types=["discrete-geometric"])

    # Assembling Result
    return g, base_state, base_args


# Describe One Level of the Hierarchy
def describe_level(g, base_state, base_args, labels, pairs, era):
    """
    Args:
        g (gt.Graph): the fitted graph
        base_state (class): base-state class of the treatment
        base_args (dict): base-state arguments of the treatment
        labels (np.ndarray): group of each community at this level
        pairs (list): (i, j, count) for each ordered pair
        era (list): era of each community
    Returns:
        dict: n_groups, description_length, and shape diagnostics
    Notes:
        The grouping is held fixed and scored as a flat blockmodel of the
        same kind as the fit. within_group_share is on raw citation counts:
        high values mean cohesive clusters, low values mean positions.
    """

    # Flat description length
    labels = contiguous(labels)
    state = strict(base_state, g, b=labels, **base_args)
    n_groups = int(labels.max()) + 1
    sizes = np.bincount(labels, minlength=n_groups)

    # Era spread of the groups
    seen = {}
    for label, value in zip(labels.tolist(), era):
        seen.setdefault(label, set()).add(value)
    multi_era = sum(1 for found in seen.values() if len(found) > 1)

    # Citations that stay inside a group
    total = sum(c for _, _, c in pairs)
    within = sum(c for i, j, c in pairs if labels[i] == labels[j])

    # Assembling Result
    return dict(n_groups=n_groups,
                description_length=float(state.entropy()),
                n_singleton_groups=int((sizes == 1).sum()),
                smallest_group=int(sizes.min()),
                median_group=float(np.median(sizes)),
                largest_group=int(sizes.max()),
                n_multi_era_groups=int(multi_era),
                within_group_share=round(within / float(total), 4))


# Temporal Organization of Each Literature at One Level
def temporal_organization(labels, pairs, era):
    """
    Args:
        labels (np.ndarray): literature of each community
        pairs (list): (i, j, count) for each ordered pair
        era (list): era of each community
    Returns:
        list: one dict per literature
    Notes:
        Specification section 11.4. Backward citations only, raw counts.
        o = share of the literature's backward citations landing on its own
        earlier communities; e = share of all backward citations that it
        receives; T = log(o / e). T is blank when the literature spans one
        era, sends or receives no backward citation, or keeps none.
    """

    # Tally backward citations
    labels = contiguous(labels)
    n_groups = int(labels.max()) + 1
    sent = np.zeros(n_groups)
    within = np.zeros(n_groups)
    received = np.zeros(n_groups)
    for i, j, count in pairs:
        if era[i] <= era[j]:
            continue
        sent[labels[i]] += count
        received[labels[j]] += count
        if labels[i] == labels[j]:
            within[labels[i]] += count
    total = sent.sum()

    # Members and eras
    members = np.bincount(labels, minlength=n_groups)
    eras_of = {}
    for label, value in zip(labels.tolist(), era):
        eras_of.setdefault(label, set()).add(value)

    # Assembling Result
    rows = []
    for group in range(n_groups):
        observed = within[group] / sent[group] if sent[group] > 0 else None
        expected = received[group] / total if total > 0 else None
        defined = (len(eras_of[group]) > 1 and observed and expected)
        rows.append(dict(
            literature=group,
            n_communities=int(members[group]),
            n_eras=len(eras_of[group]),
            first_era=min(eras_of[group]),
            last_era=max(eras_of[group]),
            backward_sent=int(sent[group]),
            backward_within=int(within[group]),
            backward_received=int(received[group]),
            observed_share="" if observed is None else round(observed, 4),
            expected_share="" if expected is None else round(expected, 4),
            temporal_org=round(math.log(observed / expected), 4)
            if defined else ""))
    return rows


# Fit One Treatment
def fit_treatment(treatment, kept, pairs, seed):
    """
    Args:
        treatment (str): "asinh", "binary", or "count"
        kept (list): node rows of the fitted communities
        pairs (list): (i, j, count) for each ordered pair
        seed (int): random seed, reset before each treatment
    Returns:
        dict: {"columns", "levels", "organization", "nested_dl", "seconds"}
    Notes:
        Base-state class and arguments go through base_state and
        base_state_args, as graph-tool 3.9 requires, with graph-tool's
        warnings promoted to errors so an unrecognised keyword stops the run.
    """

    # Seed
    gt.seed_rng(seed)
    np.random.seed(seed)
    era = [int(float(row["era"])) for row in kept]

    # Fit
    g, base_state, base_args = build_treatment(len(kept), pairs, treatment)
    started = time.time()
    state = strict(gt.minimize_nested_blockmodel_dl, g,
                   base_state=base_state, base_state_args=base_args)
    seconds = time.time() - started
    nested_dl = float(state.entropy())

    # Resolve each community's group at every level
    columns = []
    for column in chain_levels(state.get_bs(), g.num_vertices()):
        column = contiguous(column)
        if columns and int(column.max()) + 1 == int(columns[-1].max()) + 1:
            continue
        columns.append(column)
    counts = [int(column.max()) + 1 for column in columns]
    if any(a < b for a, b in zip(counts, counts[1:])):
        raise RuntimeError("group counts rise up the hierarchy: %s" % counts)

    # Score and describe each level
    levels = []
    organization = []
    for depth, column in enumerate(columns):
        row = describe_level(g, base_state, base_args, column, pairs, era)
        row["level"] = depth
        levels.append(row)
        for entry in temporal_organization(column, pairs, era):
            entry["level"] = depth
            entry["n_groups"] = row["n_groups"]
            organization.append(entry)
    best = min(row["description_length"] for row in levels)
    for row in levels:
        row["pct_over_best"] = round(
            100.0 * (row["description_length"] - best) / abs(best), 2)
        row["description_length"] = round(row["description_length"], 2)

    # Assembling Result
    return dict(columns=columns, levels=levels, organization=organization,
                nested_dl=nested_dl, seconds=seconds)


# Print One Treatment's Levels
def report_treatment(treatment, result):
    """
    Args:
        treatment (str): treatment name
        result (dict): output of fit_treatment
    Returns:
        None
    Notes:
        The level marked * has the shortest flat description.
    """

    # Header
    print("    nested description length: %.2f   (%.1fs)"
          % (result["nested_dl"], result["seconds"]))
    print("    level  groups   flat DL      over best  singletons  "
          "sizes min/med/max   multi-era  within-group")

    # Rows
    for row in result["levels"]:
        mark = "*" if row["pct_over_best"] == 0 else " "
        print("   %s %3d   %6d  %12.2f  %7.2f%%  %9d   %5d/%5.0f/%5d   "
              "%8d   %10.1f%%"
              % (mark, row["level"], row["n_groups"],
                 row["description_length"], row["pct_over_best"],
                 row["n_singleton_groups"], row["smallest_group"],
                 row["median_group"], row["largest_group"],
                 row["n_multi_era_groups"],
                 100.0 * row["within_group_share"]), flush=True)


# Write a List of Dicts as CSV
def write_rows(path, fieldnames, rows):
    """
    Args:
        path (str): destination
        fieldnames (list): column order
        rows (list): dicts holding at least those columns
    Returns:
        str: the path written
    Notes:
        Columns not named in fieldnames are left out.
    """

    # Write
    with open(path, "w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=fieldnames,
                                extrasaction="ignore")
        writer.writeheader()
        writer.writerows(rows)
    return path


# Run the Test Fit
def main():
    """
    Args:
        none; reads the command line
    Returns:
        None
    Notes:
        A treatment that fails is reported and the others still run, because
        finding out which treatments this build accepts is part of the test.
    """

    # Arguments
    parser = argparse.ArgumentParser(
        description="Single test fit of the community-level blockmodel")
    parser.add_argument("--nodes", required=True)
    parser.add_argument("--edges", required=True)
    parser.add_argument("--out", required=True)
    parser.add_argument("--min-articles", type=int, default=5,
                        help="fewest caffeine articles a fitted community "
                             "holds (default 5)")
    parser.add_argument("--seed", type=int, default=20261217)
    parser.add_argument("--threads", type=int, default=1,
                        help="OpenMP threads; 1 makes a seed repeatable "
                             "(default 1)")
    parser.add_argument("--treatments", default=",".join(TREATMENTS),
                        help="comma-separated subset of: %s"
                             % ", ".join(TREATMENTS))
    args = parser.parse_args()

    # Validation
    wanted = [name.strip() for name in args.treatments.split(",")]
    for name in wanted:
        if name not in TREATMENTS:
            raise ValueError("unknown treatment: %s" % name)

    # Environment
    print("fit_community_literatures.py -- single test fit")
    print("================================================\n")
    print("graph-tool", gt.__version__)
    if hasattr(gt, "openmp_set_num_threads"):
        gt.openmp_set_num_threads(args.threads)
        print("threads:", args.threads)
    else:
        print("NOTE: this build cannot pin threads")

    # Inputs
    selected = select_inputs(read_rows(args.nodes), read_rows(args.edges),
                             args.min_articles)
    kept = selected["kept"]
    pairs = selected["pairs"]
    print("\n--- inputs ---")
    for item, value in selected["summary"]:
        print("    %-40s %s" % (item, value))
    os.makedirs(args.out, exist_ok=True)
    written = [write_rows(os.path.join(args.out, "input_summary.csv"),
                          ["item", "value"],
                          [dict(item=i, value=v)
                           for i, v in selected["summary"]])]

    # Fits
    info = [("graph_tool", gt.__version__), ("seed", args.seed),
            ("threads", args.threads), ("min_articles", args.min_articles)]
    level_rows = []
    organization_rows = []
    for name in wanted:
        print("\n--- treatment: %s ---" % name, flush=True)
        try:
            # Attempt the fit
            result = fit_treatment(name, kept, pairs, args.seed)

        except Exception as error:
            # Report and move to the next treatment
            print("    FAILED: %s: %s" % (type(error).__name__, error),
                  flush=True)
            info.append((name + "_outcome", "FAILED: %s: %s"
                         % (type(error).__name__, error)))
            continue

        # Report
        report_treatment(name, result)
        best = min(result["levels"], key=lambda r: r["pct_over_best"])
        info += [(name + "_outcome", "OK"),
                 (name + "_groups_per_level",
                  " ".join(str(r["n_groups"]) for r in result["levels"])),
                 (name + "_nested_description_length",
                  round(result["nested_dl"], 2)),
                 (name + "_best_supported_groups", best["n_groups"]),
                 (name + "_fit_seconds", round(result["seconds"], 1))]

        # Collect
        for row in result["levels"]:
            row["treatment"] = name
            level_rows.append(row)
        for row in result["organization"]:
            row["treatment"] = name
            organization_rows.append(row)

        # Assignments
        depths = range(len(result["columns"]))
        assignments = []
        for position, node in enumerate(kept):
            entry = dict(community_key=node["community_key"],
                         era=node["era"], community=node["community"],
                         n_source=node["n_source"])
            for depth in depths:
                entry["literature_l%d" % depth] = int(
                    result["columns"][depth][position])
            assignments.append(entry)
        written.append(write_rows(
            os.path.join(args.out, "community_literatures_%s.csv" % name),
            ["community_key", "era", "community", "n_source"]
            + ["literature_l%d" % depth for depth in depths], assignments))

    # Summaries
    written.append(write_rows(
        os.path.join(args.out, "level_summary.csv"),
        ["treatment", "level", "n_groups", "description_length",
         "pct_over_best", "n_singleton_groups", "smallest_group",
         "median_group", "largest_group", "n_multi_era_groups",
         "within_group_share"], level_rows))
    written.append(write_rows(
        os.path.join(args.out, "temporal_organization.csv"),
        ["treatment", "level", "n_groups", "literature", "n_communities",
         "n_eras", "first_era", "last_era", "backward_sent",
         "backward_within", "backward_received", "observed_share",
         "expected_share", "temporal_org"], organization_rows))
    written.append(write_rows(
        os.path.join(args.out, "run_info.csv"), ["item", "value"],
        [dict(item=i, value=v) for i, v in info]))

    # Assembling Result
    print("\nwrote:")
    for path in written:
        print("   ", path)
    failed = [i for i, v in info if str(v).startswith("FAILED")]
    print("\n%s" % ("OK" if not failed else
                    "FINISHED WITH FAILURES: " + ", ".join(failed)))


if __name__ == "__main__":
    main()
