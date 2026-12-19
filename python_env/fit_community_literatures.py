# fit_community_literatures.py
# Nested degree-corrected blockmodel on the community network, from one or
# more seeds, with the last era assigned after the fit.
#
# Jonathan H. Morgan and Sarah Delmar
# 17 December 2026
#
# Run, from the repository root:
#     /opt/gt-env/bin/python python_env/fit_community_literatures.py \
#         --nodes data/literatures/alpha1.00_g120_e14/community_nodes.csv \
#         --edges data/literatures/alpha1.00_g120_e14/community_edges.csv \
#         --out   data/literatures_community/alpha1.00_g120_e14_seeds \
#         --seeds 20
#
# What this fits. Nodes are the communities of the primary specification that
# hold at least five caffeine articles. A directed edge runs from community a
# to community b when articles of a cite works of b. A community's citations
# to itself are dropped, and a community left without any tie is not fitted.
#
# Treatments of the citation count (--treatments, default asinh):
#     asinh    one edge per pair; asinh(count) as a real-valued edge covariate
#     binary   one edge per pair; no covariate
#     count    one edge per pair; the raw count as a discrete edge covariate
#
# The truncation adjustment. Nothing fitted cites the last era, so a directed
# blockmodel sets its communities apart for want of an incoming side. After
# each fit:
#     1. The last era's communities are set aside.
#     2. A fitted group that no longer spans two eras is not a literature,
#        and any member it has left is set aside as well.
#     3. Each community set aside is assigned to the literature whose members
#        cite the same mix of literatures that it does. Profiles come from
#        the members the fit placed; assigned communities never feed back.
# The rule is not "the literature it cites most". Temporal organization is
# the share of backward citations that stay inside a literature, and that
# rule would maximize it by construction.
#
# The rule is checked in every run by leave-one-out on the communities the
# fit did place: hide a community's literature, derive it again from its
# outgoing citations alone, and compare.
#
# Description lengths are comparable between the levels of one fit. They are
# not comparable between treatments, which describe different data.
#
# Output, in --out:
#     seed_literatures.csv        one row per treatment, seed, and community
#     seed_summary.csv            one row per treatment and seed
#     level_summary.csv           one row per treatment, seed, and level
#     temporal_organization.csv   one row per treatment, seed, and literature
#     seed_agreement.csv          adjusted Rand index between pairs of seeds
#     coassignment_<treatment>.csv  share of seeds placing two communities
#                                 in the same literature (two or more seeds)
#     input_summary.csv           what was kept and what was dropped
#     run_info.csv                versions and settings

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
MATCH_MASSES = ("pairs", "asinh")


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


# Adjusted Rand Index Between Two Partitions
def adjusted_rand(first, second):
    """
    Args:
        first (array-like): labels of the first partition
        second (array-like): labels of the second partition, same objects
    Returns:
        float: adjusted Rand index; 1.0 when both partitions are trivial
    Notes:
        Written out because scikit-learn is not in the graph-tool
        environment.
    """

    # Validation
    first = contiguous(first)
    second = contiguous(second)
    if len(first) != len(second):
        raise ValueError("partitions cover different numbers of objects")

    # Contingency table
    table = np.zeros((int(first.max()) + 1, int(second.max()) + 1))
    np.add.at(table, (first, second), 1)

    # Pair counts
    together = (table * (table - 1) / 2.0).sum()
    rows = table.sum(axis=1)
    columns = table.sum(axis=0)
    in_first = (rows * (rows - 1) / 2.0).sum()
    in_second = (columns * (columns - 1) / 2.0).sum()
    n = float(len(first))
    expected = in_first * in_second / (n * (n - 1) / 2.0)
    ceiling = (in_first + in_second) / 2.0

    # Assembling Result
    if ceiling == expected:
        return 1.0
    return float((together - expected) / (ceiling - expected))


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
        ("communities_in_last_era", sum(1 for e in era if e == max(era))),
        ("last_era", max(era)),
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
        These describe the fit before the truncation adjustment.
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


# Helper Function for adjust_last_era: literatures and communities set aside
def _split_fitted(labels, era):
    """
    Args:
        labels (np.ndarray): fitted group of each community
        era (list): era of each community
    Returns:
        tuple: (sorted list of literature labels, dict position -> literature
                for placed communities, list of positions set aside)
    Notes:
        A group is a literature when, without the last era, it still spans
        at least two eras. Everything else is set aside for assignment.
    """

    # Eras each group spans without the last era
    last = max(era)
    spans = {}
    for label, value in zip(labels.tolist(), era):
        if value < last:
            spans.setdefault(label, set()).add(value)
    literatures = sorted(label for label, found in spans.items()
                         if len(found) >= 2)
    keep = set(literatures)

    # Placed and set aside
    placed = {}
    aside = []
    for position, (label, value) in enumerate(zip(labels.tolist(), era)):
        if value < last and label in keep:
            placed[position] = label
        else:
            aside.append(position)

    # Assembling Result
    return literatures, placed, aside


# Helper Function for adjust_last_era: outgoing citation profiles
def _out_profiles(pairs, placed, literatures, mass):
    """
    Args:
        pairs (list): (i, j, count) for each ordered pair
        placed (dict): position -> literature, for placed communities
        literatures (list): literature labels
        mass (str): "pairs" counts each cited community once; "asinh" sums
            asinh(count)
    Returns:
        dict: position -> np.ndarray over literatures, for every community
            with at least one tie to a placed community
    Notes:
        Ties to communities that are themselves set aside carry no
        literature and are ignored.
    """

    # Validation
    if mass not in MATCH_MASSES:
        raise ValueError("unknown match mass: %s" % mass)

    # Accumulate
    column = {label: k for k, label in enumerate(literatures)}
    profiles = {}
    for i, j, count in pairs:
        if j not in placed:
            continue
        amount = 1.0 if mass == "pairs" else math.asinh(count)
        if i not in profiles:
            profiles[i] = np.zeros(len(literatures))
        profiles[i][column[placed[j]]] += amount

    # Assembling Result
    return profiles


# Helper Function for adjust_last_era: best-matching literature
def _match_literature(profile, blocks, literatures, own=None, alpha=0.5):
    """
    Args:
        profile (np.ndarray): the community's outgoing profile
        blocks (dict): literature -> summed profile of its placed members
        literatures (list): literature labels
        own: the community's literature when it is itself a placed member,
            so its profile is removed from that block first (leave-one-out)
        alpha (float): pseudo-count added to every cell of a block profile
    Returns:
        tuple: (best literature, its share of the likelihood)
    Notes:
        Multinomial log-likelihood of the profile under each literature's
        mix, which is the outgoing-edge term of the degree-corrected
        blockmodel. The share is the softmax weight of the best literature.
    """

    # Log-likelihood under each literature
    scores = []
    for label in literatures:
        block = blocks[label] - profile if label == own else blocks[label]
        mix = (block + alpha) / (block.sum() + alpha * len(literatures))
        scores.append(float((profile * np.log(mix)).sum()))
    scores = np.asarray(scores)

    # Assembling Result
    weights = np.exp(scores - scores.max())
    best = int(np.argmax(scores))
    return literatures[best], float(weights[best] / weights.sum())


# Assign the Last Era After the Fit
def adjust_last_era(labels, pairs, era, mass="pairs"):
    """
    Args:
        labels (np.ndarray): fitted group of each community
        pairs (list): (i, j, count) for each ordered pair
        era (list): era of each community
        mass (str): "pairs" or "asinh"; see _out_profiles
    Returns:
        dict: {"literature": list, one label per community or None,
               "assigned": list of bool, "share": list of float or None,
               "summary": dict of counts and leave-one-out accuracy}
    Notes:
        One pass. Assigned communities do not change the block profiles.
        A community with no tie to a placed community stays unassigned.
        Leave-one-out runs over placed communities that have a profile;
        the baseline is the share of them in the largest literature.
    """

    # Split
    labels = contiguous(labels)
    literatures, placed, aside = _split_fitted(labels, era)
    if len(literatures) < 2:
        raise RuntimeError("fewer than two literatures span two eras "
                           "without the last era")

    # Profiles
    profiles = _out_profiles(pairs, placed, literatures, mass)
    blocks = {label: np.zeros(len(literatures)) for label in literatures}
    for position, label in placed.items():
        if position in profiles:
            blocks[label] += profiles[position]

    # Leave-one-out check on placed communities
    last = max(era)
    tested = [p for p in placed if p in profiles]
    hits = [_match_literature(profiles[p], blocks, literatures,
                              own=placed[p])[0] == placed[p] for p in tested]
    previous = [h for p, h in zip(tested, hits) if era[p] == last - 1]
    sizes = np.bincount([literatures.index(placed[p]) for p in tested])

    # Assign the communities set aside
    literature = [placed.get(p) for p in range(len(labels))]
    assigned = [False] * len(labels)
    share = [None] * len(labels)
    same_group = 0
    in_literature = 0
    for position in aside:
        if position not in profiles:
            continue
        best, weight = _match_literature(profiles[position], blocks,
                                         literatures)
        literature[position] = best
        assigned[position] = True
        share[position] = round(weight, 4)
        if int(labels[position]) in blocks:
            in_literature += 1
            same_group += int(best == int(labels[position]))

    # Assembling Result
    summary = dict(
        n_fitted_groups=int(labels.max()) + 1,
        n_literatures=len(literatures),
        n_set_aside=len(aside),
        n_assigned=int(sum(assigned)),
        n_unassigned=len(aside) - int(sum(assigned)),
        loo_tested=len(tested),
        loo_accuracy=round(float(np.mean(hits)), 4),
        loo_accuracy_previous_era=round(float(np.mean(previous)), 4)
        if previous else "",
        loo_baseline=round(float(sizes.max()) / len(tested), 4),
        last_era_fitted_in_literature=in_literature,
        last_era_same_literature=same_group)
    return dict(literature=literature, assigned=assigned, share=share,
                summary=summary)


# Temporal Organization of Each Literature
def temporal_organization(literature, pairs, era):
    """
    Args:
        literature (list): literature of each community, or None
        pairs (list): (i, j, count) for each ordered pair
        era (list): era of each community
    Returns:
        list: one dict per literature
    Notes:
        Backward citations only, raw counts, between communities that both
        carry a literature. observed_share = share of the literature's
        backward citations landing on its own earlier communities;
        expected_share = share of all backward citations that it receives.
        The components are written so that another normalization can be
        computed from the file. temporal_org = log(observed / expected),
        blank where it is undefined.
    """

    # Tally backward citations
    found = sorted(set(l for l in literature if l is not None))
    column = {label: k for k, label in enumerate(found)}
    sent = np.zeros(len(found))
    within = np.zeros(len(found))
    received = np.zeros(len(found))
    for i, j, count in pairs:
        if era[i] <= era[j] or literature[i] is None or literature[j] is None:
            continue
        sent[column[literature[i]]] += count
        received[column[literature[j]]] += count
        if literature[i] == literature[j]:
            within[column[literature[i]]] += count
    total = sent.sum()

    # Members and eras
    members = {}
    eras_of = {}
    for label, value in zip(literature, era):
        if label is not None:
            members[label] = members.get(label, 0) + 1
            eras_of.setdefault(label, set()).add(value)

    # Assembling Result
    rows = []
    for label in found:
        k = column[label]
        observed = within[k] / sent[k] if sent[k] > 0 else None
        expected = received[k] / total if total > 0 else None
        defined = bool(observed and expected)
        rows.append(dict(
            literature=label,
            n_communities=members[label],
            n_eras=len(eras_of[label]),
            first_era=min(eras_of[label]),
            last_era=max(eras_of[label]),
            backward_sent=int(sent[k]),
            backward_within=int(within[k]),
            backward_received=int(received[k]),
            observed_share="" if observed is None else round(observed, 4),
            expected_share="" if expected is None else round(expected, 4),
            temporal_org=round(math.log(observed / expected), 4)
            if defined else ""))
    return rows


# Fit One Treatment From One Seed
def fit_once(treatment, kept, pairs, seed, mass):
    """
    Args:
        treatment (str): "asinh", "binary", or "count"
        kept (list): node rows of the fitted communities
        pairs (list): (i, j, count) for each ordered pair
        seed (int): random seed
        mass (str): match mass for the truncation adjustment
    Returns:
        dict: {"levels", "best_level", "fitted", "adjusted", "organization",
               "nested_dl", "seconds"}
    Notes:
        Base-state class and arguments go through base_state and
        base_state_args, as graph-tool 3.9 requires, with graph-tool's
        warnings promoted to errors so an unrecognised keyword stops the
        run. The adjustment is applied to the level with the shortest flat
        description.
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
        if columns and int(column.max()) == int(columns[-1].max()):
            continue
        columns.append(column)
    counts = [int(column.max()) + 1 for column in columns]
    if any(a < b for a, b in zip(counts, counts[1:])):
        raise RuntimeError("group counts rise up the hierarchy: %s" % counts)

    # Score and describe each level
    levels = []
    for depth, column in enumerate(columns):
        row = describe_level(g, base_state, base_args, column, pairs, era)
        row["level"] = depth
        levels.append(row)
    best = min(levels, key=lambda r: r["description_length"])
    for row in levels:
        row["pct_over_best"] = round(
            100.0 * (row["description_length"] - best["description_length"])
            / abs(best["description_length"]), 2)
    for row in levels:
        row["description_length"] = round(row["description_length"], 2)

    # Truncation adjustment at the best-supported level
    fitted = columns[best["level"]]
    adjusted = adjust_last_era(fitted, pairs, era, mass)
    organization = temporal_organization(adjusted["literature"], pairs, era)

    # Assembling Result
    return dict(levels=levels, best_level=best["level"], fitted=fitted,
                adjusted=adjusted, organization=organization,
                nested_dl=nested_dl, seconds=seconds)


# Print One Fit
def report_fit(result):
    """
    Args:
        result (dict): output of fit_once
    Returns:
        None
    Notes:
        The level marked * has the shortest flat description.
    """

    # Levels
    print("    nested description length: %.2f   (%.1fs)"
          % (result["nested_dl"], result["seconds"]))
    print("    level  groups   flat DL      over best  singletons  "
          "sizes min/med/max   multi-era  within-group")
    for row in result["levels"]:
        mark = "*" if row["level"] == result["best_level"] else " "
        print("   %s %3d   %6d  %12.2f  %7.2f%%  %9d   %5d/%5.0f/%5d   "
              "%8d   %10.1f%%"
              % (mark, row["level"], row["n_groups"],
                 row["description_length"], row["pct_over_best"],
                 row["n_singleton_groups"], row["smallest_group"],
                 row["median_group"], row["largest_group"],
                 row["n_multi_era_groups"],
                 100.0 * row["within_group_share"]))

    # Adjustment
    s = result["adjusted"]["summary"]
    print("    adjustment: %d fitted group(s) -> %d literature(s); "
          "%d set aside, %d assigned, %d unassigned"
          % (s["n_fitted_groups"], s["n_literatures"], s["n_set_aside"],
             s["n_assigned"], s["n_unassigned"]))
    print("    leave-one-out: %.1f%% recovered (previous era %s; "
          "baseline %.1f%%; n = %d)"
          % (100.0 * s["loo_accuracy"],
             "n/a" if s["loo_accuracy_previous_era"] == ""
             else "%.1f%%" % (100.0 * s["loo_accuracy_previous_era"]),
             100.0 * s["loo_baseline"], s["loo_tested"]), flush=True)


# Agreement and Co-assignment Across Seeds
def compare_seeds(treatment, seeds, partitions, kept, out_dir):
    """
    Args:
        treatment (str): treatment name
        seeds (list): seeds that finished, in order
        partitions (list): literature list per seed, None where unassigned
        kept (list): node rows of the fitted communities
        out_dir (str): output folder
    Returns:
        tuple: (list of agreement rows, path of the co-assignment file)
    Notes:
        Agreement is the adjusted Rand index over communities that carry a
        literature in both seeds. Co-assignment is the share of seeds
        placing two communities in the same literature, over the seeds in
        which both carry one; pairs never placed together are not written.
    """

    # Pairwise agreement
    agreement = []
    for a in range(len(seeds)):
        for b in range(a + 1, len(seeds)):
            both = [p for p in range(len(kept))
                    if partitions[a][p] is not None
                    and partitions[b][p] is not None]
            agreement.append(dict(
                treatment=treatment, seed_a=seeds[a], seed_b=seeds[b],
                n_communities=len(both),
                adjusted_rand=round(adjusted_rand(
                    [partitions[a][p] for p in both],
                    [partitions[b][p] for p in both]), 4)))

    # Co-assignment
    n = len(kept)
    together = np.zeros((n, n))
    present = np.zeros((n, n))
    for partition in partitions:
        has = np.asarray([label is not None for label in partition])
        code = np.asarray([-1 if label is None else label
                           for label in partition])
        both = np.outer(has, has)
        present += both
        together += both & (code[:, None] == code[None, :])
    rows = []
    for i in range(n):
        for j in range(i + 1, n):
            if together[i, j] > 0:
                rows.append(dict(
                    community_i=kept[i]["community_key"],
                    community_j=kept[j]["community_key"],
                    n_seeds_both=int(present[i, j]),
                    n_seeds_together=int(together[i, j]),
                    share_together=round(together[i, j] / present[i, j], 4)))
    path = write_rows(
        os.path.join(out_dir, "coassignment_%s.csv" % treatment),
        ["community_i", "community_j", "n_seeds_both", "n_seeds_together",
         "share_together"], rows)

    # Assembling Result
    return agreement, path


# Run the Fits
def main():
    """
    Args:
        none; reads the command line
    Returns:
        None
    Notes:
        Seeds run one after another on one thread, so that a seed names a
        repeatable fit. A fit that fails is reported and the rest still run.
    """

    # Arguments
    parser = argparse.ArgumentParser(
        description="Community-level blockmodel with the last era assigned "
                    "after the fit")
    parser.add_argument("--nodes", required=True)
    parser.add_argument("--edges", required=True)
    parser.add_argument("--out", required=True)
    parser.add_argument("--min-articles", type=int, default=5,
                        help="fewest caffeine articles a fitted community "
                             "holds (default 5)")
    parser.add_argument("--seed", type=int, default=20261217,
                        help="first seed (default 20261217)")
    parser.add_argument("--seeds", type=int, default=1,
                        help="number of seeds, counted up from --seed "
                             "(default 1)")
    parser.add_argument("--threads", type=int, default=1,
                        help="OpenMP threads; 1 makes a seed repeatable "
                             "(default 1)")
    parser.add_argument("--treatments", default="asinh",
                        help="comma-separated subset of: %s (default asinh)"
                             % ", ".join(TREATMENTS))
    parser.add_argument("--match-mass", default="pairs",
                        choices=MATCH_MASSES,
                        help="what an outgoing tie counts for when the last "
                             "era is assigned (default pairs)")
    args = parser.parse_args()

    # Validation
    wanted = [name.strip() for name in args.treatments.split(",")]
    for name in wanted:
        if name not in TREATMENTS:
            raise ValueError("unknown treatment: %s" % name)
    if args.seeds < 1:
        raise ValueError("--seeds must be at least 1")
    seeds = [args.seed + k for k in range(args.seeds)]

    # Environment
    print("fit_community_literatures.py")
    print("============================\n")
    print("graph-tool", gt.__version__)
    if hasattr(gt, "openmp_set_num_threads"):
        gt.openmp_set_num_threads(args.threads)
        print("threads:", args.threads)
    else:
        print("NOTE: this build cannot pin threads")
    print("treatments: %s   seeds: %d from %d   match mass: %s"
          % (", ".join(wanted), len(seeds), seeds[0], args.match_mass))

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
    literature_rows = []
    summary_rows = []
    level_rows = []
    organization_rows = []
    agreement_rows = []
    failures = []
    for name in wanted:
        finished = []
        partitions = []
        for seed in seeds:
            print("\n--- %s, seed %d ---" % (name, seed), flush=True)
            try:
                # Attempt the fit
                result = fit_once(name, kept, pairs, seed, args.match_mass)

            except Exception as error:
                # Report and move on
                print("    FAILED: %s: %s" % (type(error).__name__, error),
                      flush=True)
                failures.append("%s seed %d: %s: %s"
                                % (name, seed, type(error).__name__, error))
                continue

            # Report
            report_fit(result)
            adjusted = result["adjusted"]
            finished.append(seed)
            partitions.append(adjusted["literature"])

            # Collect
            row = dict(adjusted["summary"], treatment=name, seed=seed,
                       groups_per_level=" ".join(
                           str(r["n_groups"]) for r in result["levels"]),
                       best_level=result["best_level"],
                       nested_description_length=round(result["nested_dl"], 2),
                       fit_seconds=round(result["seconds"], 1))
            summary_rows.append(row)
            for level in result["levels"]:
                level_rows.append(dict(level, treatment=name, seed=seed))
            for entry in result["organization"]:
                organization_rows.append(dict(entry, treatment=name,
                                              seed=seed))
            for position, node in enumerate(kept):
                label = adjusted["literature"][position]
                share = adjusted["share"][position]
                literature_rows.append(dict(
                    treatment=name, seed=seed,
                    community_key=node["community_key"], era=node["era"],
                    community=node["community"], n_source=node["n_source"],
                    fitted_group=int(result["fitted"][position]),
                    literature="" if label is None else label,
                    assigned_after_fit=int(adjusted["assigned"][position]),
                    assignment_share="" if share is None else share))

        # Across seeds
        if len(finished) > 1:
            agreement, path = compare_seeds(name, finished, partitions,
                                            kept, args.out)
            agreement_rows += agreement
            written.append(path)
            values = [row["adjusted_rand"] for row in agreement]
            print("\n--- %s across %d seeds ---" % (name, len(finished)))
            print("    adjusted Rand between seeds: min %.3f  median %.3f  "
                  "max %.3f" % (min(values), float(np.median(values)),
                                max(values)))
            counts = [row["n_literatures"] for row in summary_rows
                      if row["treatment"] == name]
            print("    literatures per seed: min %d  median %.0f  max %d"
                  % (min(counts), float(np.median(counts)), max(counts)),
                  flush=True)

    # Write
    written.append(write_rows(
        os.path.join(args.out, "seed_literatures.csv"),
        ["treatment", "seed", "community_key", "era", "community",
         "n_source", "fitted_group", "literature", "assigned_after_fit",
         "assignment_share"], literature_rows))
    written.append(write_rows(
        os.path.join(args.out, "seed_summary.csv"),
        ["treatment", "seed", "groups_per_level", "best_level",
         "nested_description_length", "n_fitted_groups", "n_literatures",
         "n_set_aside", "n_assigned", "n_unassigned", "loo_tested",
         "loo_accuracy", "loo_accuracy_previous_era", "loo_baseline",
         "last_era_fitted_in_literature", "last_era_same_literature",
         "fit_seconds"], summary_rows))
    written.append(write_rows(
        os.path.join(args.out, "level_summary.csv"),
        ["treatment", "seed", "level", "n_groups", "description_length",
         "pct_over_best", "n_singleton_groups", "smallest_group",
         "median_group", "largest_group", "n_multi_era_groups",
         "within_group_share"], level_rows))
    written.append(write_rows(
        os.path.join(args.out, "temporal_organization.csv"),
        ["treatment", "seed", "literature", "n_communities", "n_eras",
         "first_era", "last_era", "backward_sent", "backward_within",
         "backward_received", "observed_share", "expected_share",
         "temporal_org"], organization_rows))
    if agreement_rows:
        written.append(write_rows(
            os.path.join(args.out, "seed_agreement.csv"),
            ["treatment", "seed_a", "seed_b", "n_communities",
             "adjusted_rand"], agreement_rows))
    info = [("graph_tool", gt.__version__), ("first_seed", seeds[0]),
            ("n_seeds", len(seeds)), ("threads", args.threads),
            ("min_articles", args.min_articles),
            ("treatments", " ".join(wanted)),
            ("match_mass", args.match_mass),
            ("failures", len(failures))]
    info += [("failure_%d" % (k + 1), text)
             for k, text in enumerate(failures)]
    written.append(write_rows(os.path.join(args.out, "run_info.csv"),
                              ["item", "value"],
                              [dict(item=i, value=v) for i, v in info]))

    # Assembling Result
    print("\nwrote:")
    for path in written:
        print("   ", path)
    print("\n%s" % ("OK" if not failures else
                    "FINISHED WITH %d FAILURE(S)" % len(failures)))


if __name__ == "__main__":
    main()
