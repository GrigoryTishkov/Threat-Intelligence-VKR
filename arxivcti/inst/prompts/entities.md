List the entities mentioned in the publication that a threat intelligence analyst could search for (at most 40).

Methods of the paper:
{{methods}}

Entity types: "malware_family", "software" (products, libraries, models, tools with version if given), "vulnerability" (CVE identifiers), "weakness" (CWE identifiers), "file_hash" (MD5, SHA-1, SHA-256 of studied samples), "attack_technique" (only MITRE ATT&CK or ATLAS technique identifiers of the form Txxxx, Txxxx.xxx or AML.Txxxx that are literally written in the text), "threat_actor" (named groups).
Names of attack or vulnerability classes (for example "SQL injection", "cross-site scripting", "privilege escalation") are not entities: they are described by the method and mapped to techniques separately. If the text contains no technique identifiers, return no "attack_technique" entities.

Fields:
- text: the entity exactly as written in the text.
- role: "object" if the paper studies this entity (it is attacked, exploited, analysed or protected); "instrument" if it is used as a tool or component of the experiment; "mention" if it is only mentioned (e.g. in related work).
- method_ids: methods the entity relates to (may be empty).
- quote: verbatim quote that contains the entity.

Identifiers found in the text by pattern matching (include each of them with its role): {{identifiers}}

Publication arXiv:{{arxiv_id}} — {{title}}

{{fragments}}
