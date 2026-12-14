"""Saved-cluster and table-only workers need no clustering estimator imports."""

import json
import os
from pathlib import Path
import subprocess
import sys
import unittest


PYTHON_ROOT = Path(os.environ.get(
    "COHORTCONTRAST_PYTHON", Path(__file__).resolve().parents[2] / "inst/python"
))


class ClusteringDependencyTests(unittest.TestCase):
    def test_import_and_empty_cohort_do_not_load_fitting_dependencies(self):
        script = """
import json, sys
sys.path.insert(0, sys.argv[1])
import pandas as pd
from clustering.clustering import cluster_patient_features
result = cluster_patient_features(pd.DataFrame())
print(json.dumps({
    'estimator_modules': [name for name in sys.modules
                          if name == 'sklearn' or name.startswith('sklearn.')
                          or name == 'sklearn_extra' or name.startswith('sklearn_extra.')],
    'labels': result['cluster_labels'].tolist(),
    'algorithm': result['algorithm'],
    'cluster_count': result['optimal_cluster_count'],
    'silhouette': result['best_silhouette_score'],
}))
"""
        run = subprocess.run(
            [sys.executable, "-c", script, str(PYTHON_ROOT)],
            text=True, capture_output=True, check=True,
            env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"},
        )
        result = json.loads(run.stdout)
        self.assertEqual(result, dict(estimator_modules=[], labels=[],
                                     algorithm="kmedoids", cluster_count=2, silhouette=0.))

    def test_both_fitting_algorithms_remain_available(self):
        import numpy as np
        import pandas as pd
        sys.path.insert(0, str(PYTHON_ROOT))
        from clustering.clustering import cluster_patient_features

        rng = np.random.default_rng(42)
        matrix = pd.DataFrame(np.r_[rng.normal(-3, .15, (12, 6)),
                                    rng.normal(3, .15, (12, 6))])
        for cutoff, algorithm in ((50000, "kmedoids"), (20, "minibatch_kmeans")):
            with self.subTest(algorithm=algorithm):
                result = cluster_patient_features(
                    matrix, pca_components=4, k_value=2,
                    minibatch_kmeans_cutoff_patients=cutoff,
                )
                labels = result["cluster_labels"]
                self.assertEqual(result["algorithm"], algorithm)
                self.assertEqual(result["optimal_cluster_count"], 2)
                self.assertEqual(len(set(labels[:12])), 1)
                self.assertEqual(len(set(labels[12:])), 1)
                self.assertNotEqual(labels[0], labels[-1])
                self.assertGreater(result["best_silhouette_score"], .8)


if __name__ == "__main__":
    unittest.main()
