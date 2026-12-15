When you are done, end your final message with exactly one line of the form

RESULT {"valueName": "...", "stateColumn": "...", "segmentations": {...}, "populations": [...], "contacts": {...}, "conclusions": [...]}

with these fields (leave out one you have nothing for):

- `segmentations`: every segmentation you made, as `{"<value name>": "<the channel it segments>"}`;
- `valueName`: the segmentation your tracks are in; `stateColumn`: the obs column of a behaviour state, if you made one;
- `populations`: every population you gated, as `{"valueName": "...", "popType": "flow", "path": "/...", "markers": {"<channel>": true or false}}`;
- `contacts`: the contact column on your tracked cells, as `{"valueName": "...", "column": "...", "idColumn": "<the column naming the partner's label>", "partnerValueName": "..."}`;
- `conclusions`: one per question, as `{"effect": "q1", "direction": "<one of the question's answers>", "groups": ["<first>", "<second>"], "measure": "...", "statistic": "<e.g. pValue>", "value": <number>, "n": <number>, "nUnit": "<what one n is: cells, tracks, images, ...>", "support": "..."}` (`groups` only for a question about the groups, and needed there: its direction is the first group's against the second's).

{support}
