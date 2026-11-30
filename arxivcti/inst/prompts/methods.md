Identify the methods that this publication itself studies (at most 6). A paper may describe several methods, for example an attack and a defence against it.

Identify the authors' main contributions first. Treat stages, implementation components, parameter settings and ablation variants of one approach as part of that method. Describe stages together under one method_id. Create another method only for a distinct contribution of a different type or one with its own independently evaluated outcome. A separately timed component alone is not a second contribution. A benchmark or a systematic study can itself be a security assessment.

Fields for each method:
- method_id: "M1", "M2", ... in order of appearance.
- name: short name of the method as used by the authors (keep the original language).
- method_type.value: "attack" (a way to compromise a system), "defense" (a way to prevent, detect or mitigate attacks) or "security_assessment" (measuring the security or robustness of systems without proposing a new attack). method_type.quote: the sentence that shows what the method is for.
- description.value: what the method achieves and how, in one or two sentences. description.quote: the sentence of the text that best states this.
- target.value: the object of the method: class of system, component, product and version as given by the authors. target.quote: the sentence that names it.

Example: a study introduces a document redaction pipeline with a detector and a reviewer. If both stages are evaluated together, return one method for the pipeline. When a paper also introduces and independently evaluates a separate privacy audit, give that audit its own method_id.

Publication arXiv:{{arxiv_id}} — {{title}}

{{fragments}}
