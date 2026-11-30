For each method listed below, describe what the attacker needs and which defences the authors propose or evaluate.

Methods:
{{methods}}

Fields for each method (one item per method_id):
- attacker.access, attacker.knowledge, attacker.resources: the access to the target, the information about it and the resources (compute, money, models, tools) the attacker needs, written in {{language}}. Leave a field as an empty string if the text says nothing about it. For a defence method describe the attacker it defends against.
- Include an access, knowledge or resource requirement only when it is explicit or directly entailed by the experimental setup. Distinguish the tested adversary from the analysts, data collectors and evaluation equipment. For a benchmark with no stated adversary, leave these fields empty.
- attacker.stated_by_authors: true if the authors state these requirements explicitly (for example in a threat model section), false if you infer them from the description of the method.
- attacker.quotes: up to 3 verbatim quotes the requirements are based on.
- attacker.intruder_category: "external" or "internal" intruder if it can be determined, otherwise "undetermined".
- attacker.fstec_level: capability level by the FSTEC threat assessment methodology if it can be determined: "N1" basic, "N2" basic increased, "N3" medium, "N4" high capabilities; otherwise "undetermined".
- defenses.reported: false if the authors do not propose or evaluate any defence or mitigation for this method; then value is "" and quotes is [].
- defenses.value and defenses.quotes: the proposed or evaluated defences, written in {{language}}, and up to 3 verbatim quotes.

Publication arXiv:{{arxiv_id}} — {{title}}

{{fragments}}
