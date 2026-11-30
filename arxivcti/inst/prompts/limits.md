For each method listed below, determine the limitations of applicability stated by the authors and how the method was validated.

Methods:
{{methods}}

Fields for each method (one item per method_id):
- limitations.reported: false if the authors state no limitations; then value is "" and quotes is [].
- A topic for future work qualifies only if the authors identify a current restriction on this method. Preserve the scope and any qualification in their wording.
- limitations.value and limitations.quotes: limitations stated by the authors, written in {{language}}, and up to 3 verbatim quotes.
- validation_type.value, one of:
  "proposed_scenario" — the method is described and argued by reasoning or a model, without experimental validation;
  "lab_experiment" — the method is tested on a testbed, dataset or reproduced vulnerabilities;
  "real_world_observation" — evidence comes from real incidents or measurements of production systems;
  "literature_synthesis" — the work systematises results of other studies.
- validation_type.quote: the sentence that shows how the method was validated.

Publication arXiv:{{arxiv_id}} — {{title}}

{{fragments}}
