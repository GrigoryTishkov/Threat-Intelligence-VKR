Map the method below to MITRE ATT&CK or MITRE ATLAS techniques. Choose only from the candidates listed; they were retrieved by similarity of their descriptions to the method.

For an attack or security assessment choose the techniques the method implements; for a defence choose the techniques it counters. Choose at most {{max_techniques}} techniques that clearly describe the method.

If no technique describes the method, set "no_match": true and return an empty list: a forced mapping would distort search by technique.

Identify the behaviour described by the paper and the behaviour covered by the candidate definition. A shared platform, a general risk or a technique mentioned only as background is insufficient. For a defence require evidence that the defence targets the specific behaviour. Use the framework that covers the behaviour being classified; the mere use of an AI tool does not establish an ATLAS match.

For each choice give a rationale in {{language}} and a verbatim quote from the method text below that justifies it.

Method ({{method_type}}): {{method_name}}
Description: {{method_description}}
Target: {{method_target}}
Method text:
{{method_quotes}}

Candidate techniques:
{{candidates}}
