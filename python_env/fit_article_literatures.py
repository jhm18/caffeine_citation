#	fit_article_literatures.py
#	Nested degree-corrected stochastic blockmodel over the article-level
#	citation graph, heuristic fit only.
#
#	Jonathan H. Morgan and Sarah Delmar
#	15 December 2026
#
#	Run, from the project root:
#		$GT_PYTHON python_env/fit_article_literatures.py \
#			--nodes data/literatures_article/article_nodes_pruned.csv.gz \
#			--edges data/literatures_article/article_edges_pruned.csv.gz \
#			--out   data/literatures_article/run_seed1 --seed 1
#
#	WHAT THIS FITS. Nodes are works; a directed edge from i to j means work i
#	cites work j. Every citation is one unweighted edge, so there are no
#	self-loops and no counts to treat as multiplicities or covariates. The
#	input is the whole corpus less the works that are cited exactly once and
#	cite nothing: such a work can only follow its one citer, so it is dropped
#	before the fit and restored afterwards from pruned_once_cited_works.csv.gz.
#
#	WHAT IT DOES NOT DO. No MCMC, no posterior, no consensus. This is the
#	45-second-class heuristic of fit_literatures.py applied to a larger graph,
#	to see what the hierarchy looks like before anything expensive is run.
#
#	THE TEST IT REPORTS. A nested hierarchy always has some level in the tens,
#	so the count at a level proves nothing. Each level's grouping is held fixed
#	and scored as a flat degree-corrected blockmodel (the audit of
#	level_entropy.py); the level with the shortest description is the one the
#	citation record best supports. The expectation is 10 to 30 literatures.
#
#	Output:
#		article_literatures.csv   one row per fitted work, its group per level
#		level_summary.csv         one row per level: groups, flat description
#		                          length, singleton groups, era spread
#		run_info.csv              versions, seed, threads, sizes, timings

import argparse
import csv
import gzip
import os
import sys
import time

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

try:
	import graph_tool.all as gt
except ModuleNotFoundError:
	GT_PYTHON = os.environ.get("GT_PYTHON", "/opt/gt-env/bin/python")
	sys.stderr.write(
		"\ngraph_tool is not importable from this interpreter.\n"
		"  running:  %s\n  need:     %s\n\nRun it as:\n    %s %s ...\n\n"
		% (sys.executable, GT_PYTHON, GT_PYTHON, os.path.basename(__file__)))
	raise SystemExit(1)

from fit_literatures import strict, chain_levels


#######################
#   INTERNAL HELPERS   #
#######################

def read_rows(path):
	"""Read a CSV, gzipped or not, into a list of dicts."""
	opener = gzip.open if path.endswith(".gz") else open
	with opener(path, "rt", newline="") as handle:
		return list(csv.DictReader(handle))


def contiguous(labels):
	"""Relabel to 0..B-1, because graph-tool counts blocks by label range."""
	_, index = np.unique(np.asarray(labels), return_inverse=True)
	return index.astype(np.int32)


def parse_eras(text):
	"""'11-17' or '11,12,13' to a set of integers; None for no restriction."""
	if not text:
		return None
	if "-" in text:
		low, high = text.split("-")
		return set(range(int(low), int(high) + 1))
	return set(int(part) for part in text.split(","))


##########################
#   BUILDING THE GRAPH   #
##########################

def build_graph(nodes, edges, eras=None):
	"""Assemble the directed, unweighted article graph.

	With eras given, only works in those eras are kept and an edge survives
	when both ends do. Works left without any edge are returned separately,
	not fitted: a vertex of degree zero tells the model nothing."""
	wanted = []
	for row in nodes:
		era = int(row["era"]) if row["era"] not in ("", "NA") else None
		if eras is not None and era not in eras:
			continue
		wanted.append((int(row["node_id"]), era, int(row["is_article"])))
	known = set(node_id for node_id, _, _ in wanted)

	pairs = []
	touched = set()
	n_self = 0
	for row in edges:
		source = int(row["sender_id"])
		target = int(row["target_id"])
		if source not in known or target not in known:
			continue
		if source == target:
			n_self += 1
			continue
		pairs.append((source, target))
		touched.add(source)
		touched.add(target)

	kept = [entry for entry in wanted if entry[0] in touched]
	left_out = [entry for entry in wanted if entry[0] not in touched]
	index = {entry[0]: position for position, entry in enumerate(kept)}

	g = gt.Graph(directed=True)
	g.add_vertex(len(kept))
	g.add_edge_list([(index[s], index[t]) for s, t in pairs])
	return g, kept, left_out, n_self


#######################
#   SCORING A LEVEL   #
#######################

def describe_level(g, labels, eras, is_article):
	"""Flat description length of one level's grouping, and its shape."""
	labels = contiguous(labels)
	state = strict(gt.BlockState, g, b=labels, deg_corr=True)
	n_groups = int(labels.max()) + 1
	sizes = np.bincount(labels, minlength=n_groups)

	#	Era Spread
	#	A group confined to one era is a slice of time, not a literature that
	#	spans eras, so the share of groups reaching more than one era is the
	#	check on whether the blocks simply track publication date.
	seen = {}
	for label, era in zip(labels.tolist(), eras):
		if era is not None:
			seen.setdefault(label, set()).add(era)
	multi_era = sum(1 for found in seen.values() if len(found) > 1)

	articles = np.bincount(labels, weights=np.asarray(is_article, dtype=float),
						   minlength=n_groups)
	return dict(n_groups=n_groups,
				description_length=float(state.entropy()),
				n_singleton_groups=int((sizes == 1).sum()),
				largest_group_share=round(float(sizes.max()) / len(labels), 4),
				n_multi_era_groups=int(multi_era),
				n_groups_with_articles=int((articles > 0).sum()))


##########################
#   EXECUTING THE FIT   #
##########################

if __name__ == "__main__":

	parser = argparse.ArgumentParser(
		description="Heuristic nested DC-SBM over the article citation graph")
	parser.add_argument("--nodes", required=True)
	parser.add_argument("--edges", required=True)
	parser.add_argument("--out", required=True)
	parser.add_argument("--seed", type=int, default=20261215)
	parser.add_argument("--threads", type=int, default=1,
						help="OpenMP threads; 1 makes a seed repeatable "
							 "(default 1)")
	parser.add_argument("--eras", default=None,
						help="restrict to these eras, e.g. 11-17; default is "
							 "the whole pruned corpus")
	args = parser.parse_args()

	print("fit_article_literatures.py -- nested DC-SBM, heuristic only")
	print("===========================================================\n")
	print("graph-tool", gt.__version__)

	#	One Thread, So a Seed Means Something
	#	graph-tool's sweeps are parallelized and parallel reductions do not sum
	#	in a fixed order; two same-seed runs of the community-level fit landed
	#	2,451 nats apart. Pinning the threads removes that source.
	threads = None
	if hasattr(gt, "openmp_set_num_threads"):
		gt.openmp_set_num_threads(args.threads)
		threads = args.threads
		print("threads:", threads)
	else:
		print("NOTE: this build has no openmp_set_num_threads; threads not pinned")
	gt.seed_rng(args.seed)
	np.random.seed(args.seed)

	started = time.time()
	nodes = read_rows(args.nodes)
	edges = read_rows(args.edges)
	g, kept, left_out, n_self = build_graph(nodes, edges, parse_eras(args.eras))
	read_seconds = time.time() - started
	eras = [entry[1] for entry in kept]
	is_article = [entry[2] for entry in kept]

	print("works fitted:   %d (%d of them citing articles)"
		  % (g.num_vertices(), int(sum(is_article))))
	print("citations:      %d" % g.num_edges())
	print("left out, no edge in this graph: %d" % len(left_out))
	if n_self:
		print("WARNING: %d self-citation row(s) skipped" % n_self)
	print("read in %.1fs\n" % read_seconds, flush=True)

	#	The Fit
	#	The same call fit_literatures.py makes, less the weights: degree
	#	correction through base_state_args, with graph-tool's warnings promoted
	#	to errors so an unrecognised keyword stops the run.
	print("--- minimizing description length ---", flush=True)
	started = time.time()
	state = strict(gt.minimize_nested_blockmodel_dl, g,
				   base_state_args=dict(deg_corr=True))
	fit_seconds = time.time() - started
	nested_dl = float(state.entropy())
	columns = chain_levels(state.get_bs(), g.num_vertices())
	counts = [len(np.unique(column)) for column in columns]
	print("    groups per level:", counts)
	print("    nested description length: %.2f" % nested_dl)
	print("    %.1fs\n" % fit_seconds, flush=True)

	if any(a < b for a, b in zip(counts, counts[1:])):
		raise SystemExit("fit_article_literatures: group counts rise up the "
						 "hierarchy: %s" % counts)

	#	Each Level, Scored Flat
	print("--- scoring each level as a flat blockmodel ---", flush=True)
	results = []
	for depth, column in enumerate(columns):
		row = describe_level(g, column, eras, is_article)
		row["level"] = depth
		results.append(row)
		print("    level %2d  %6d group(s)   DL = %14.2f   singletons %5d   "
			  "multi-era %5d"
			  % (depth, row["n_groups"], row["description_length"],
				 row["n_singleton_groups"], row["n_multi_era_groups"]),
			  flush=True)

	best = min(results, key=lambda r: r["description_length"])
	for row in results:
		row["pct_over_best"] = round(
			100.0 * (row["description_length"] - best["description_length"])
			/ best["description_length"], 2)
		row["description_length"] = round(row["description_length"], 2)

	os.makedirs(args.out, exist_ok=True)

	summary_path = os.path.join(args.out, "level_summary.csv")
	with open(summary_path, "w", newline="") as handle:
		writer = csv.DictWriter(handle, fieldnames=[
			"level", "n_groups", "description_length", "pct_over_best",
			"n_singleton_groups", "largest_group_share", "n_multi_era_groups",
			"n_groups_with_articles"])
		writer.writeheader()
		writer.writerows(results)

	assignments_path = os.path.join(args.out, "article_literatures.csv")
	with open(assignments_path, "w", newline="") as handle:
		writer = csv.writer(handle)
		writer.writerow(["node_id", "era", "is_article"] +
						["literature_l%d" % depth for depth in range(len(columns))])
		for position, (node_id, era, article) in enumerate(kept):
			writer.writerow([node_id, "" if era is None else era, article] +
							[int(column[position]) for column in columns])

	info_path = os.path.join(args.out, "run_info.csv")
	with open(info_path, "w", newline="") as handle:
		writer = csv.writer(handle)
		writer.writerow(["item", "value"])
		for item, value in [
				("graph_tool", gt.__version__), ("seed", args.seed),
				("threads", threads), ("eras", args.eras or "all"),
				("works_fitted", g.num_vertices()),
				("citing_articles_fitted", int(sum(is_article))),
				("citations", g.num_edges()), ("left_out", len(left_out)),
				("groups_per_level", " ".join(str(c) for c in counts)),
				("nested_description_length", round(nested_dl, 2)),
				("best_supported_level", best["level"]),
				("best_supported_groups", best["n_groups"]),
				("fit_seconds", round(fit_seconds, 1))]:
			writer.writerow([item, value])

	#	The Verdict Line
	in_range = [r for r in results if 10 <= r["n_groups"] <= 30]
	print("\nbest-supported level: %d, with %d group(s)"
		  % (best["level"], best["n_groups"]))
	if in_range:
		for row in in_range:
			print("level with 10 to 30 groups: level %d, %d group(s), %.2f%% "
				  "over the best" % (row["level"], row["n_groups"],
									  row["pct_over_best"]))
	else:
		print("no level has between 10 and 30 groups")

	print("\nwrote:")
	for path in (assignments_path, summary_path, info_path):
		print("  ", path)
	print("\nOK")
