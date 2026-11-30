Extract the quantitative and qualitative results that this publication obtains for the methods listed below (at most 12). A value of a metric is meaningful only together with the conditions under which it was obtained, so always fill the context fields.

Prefer the findings highlighted in the abstract, contributions and conclusion. Use the corresponding measurements, including qualitative findings where appropriate. Exclude auxiliary ablations unless they support one of the main claims. Bind each value to the same experiment, metric and configuration as its cited evidence. Preserve stated hardware or virtualisation, sample size, denominator and aggregation when relevant. Do not transfer conditions from a neighbouring experiment. If the material does not establish the context, leave the unsupported field empty rather than inventing it.

Methods:
{{methods}}

Fields for each result:
- method_id: the method the result belongs to.
- metric: name of the metric, e.g. "success rate", "attack success rate", "accuracy", "cost per exploit".
- value: the number exactly as written in the text (e.g. "86.7", "40", "8.80"); for a qualitative result a short phrase.
- unit: unit of measurement as written ("%", "$", "s", "" if none).
- quote: verbatim quote that contains the value. If the value is given in a table, quote the table row exactly as it appears in the fragment (cells are separated by " | ").
- header_quote: for a value from a table, copy the complete header row that identifies the column, including cell separators and empty cells. Copy the complete data row in quote. For prose use an empty header_quote. When the column of a multi-value row cannot be identified, use supporting prose or omit that ambiguous result.
- column_header: copy the heading of the selected column exactly, or "" for prose. The result must come from the cell under that heading. When merged or repeated headings make the column ambiguous, cite explanatory prose.
- conditions.value / conditions.quote: dataset or test environment, information available to the attacker, number of attempts.
- evaluation.value / evaluation.quote: how the metric was computed.
- baseline.value / baseline.quote: what the result is compared with.
Conditions and evaluation are required: a result without them is rejected. If they are stated elsewhere in the text (for example in the experimental setup), quote that sentence. If the baseline is not stated, set its value to "" and its quote to "".
Do not report numbers cited from other papers.

Example for a different paper. Source: "We evaluated on 200 held-out documents." "Recall is the fraction of annotated spans detected." Table header: "System | Precision | Recall". Data row: "Reviewer A | 91% | 84%".
{"results":[{"method_id":"M1","metric":"Recall","value":"84","unit":"%","quote":"Reviewer A | 91% | 84%","header_quote":"System | Precision | Recall","column_header":"Recall","conditions":{"value":"200 отложенных документов","quote":"We evaluated on 200 held-out documents."},"evaluation":{"value":"доля обнаруженных размеченных фрагментов","quote":"Recall is the fraction of annotated spans detected."},"baseline":{"value":"","quote":""}}]}

Publication arXiv:{{arxiv_id}} — {{title}}

{{fragments}}
