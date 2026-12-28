# Criteria for the narrative adjudication

The adjudication covers 99 reports of the intensive-care cohort. In these reports the harm
grade indicated a high or low likelihood of residual disability, the treatment grade was
missing, and the reporter stated that no medical act had been performed. The question was
whether intensive treatment had been given or decided on in response to the incident.

| Judgment | Value in `adjudication.csv` | Criteria |
|---|---|---|
| Intensive treatment | `intensive` | The narrative states that any of the following was performed or decided on as a result of the incident: unplanned surgery, endovascular treatment or drainage, tracheal intubation, reintubation or mechanical ventilation, cardiopulmonary resuscitation or defibrillation, mechanical circulatory support, or newly started blood purification. |
| No intensive treatment | `not_intensive` | The narrative states none of the above. This includes reports with only drug treatment, topical treatment or dressing, external fixation, rehabilitation, observation or action on equipment, and reports with no mention of treatment. |
| Undeterminable | `undeterminable` | The narrative describes an event that requires immediate intensive treatment (cardiac arrest, dislodgement of an endotracheal tube, major bleeding or cardiac tamponade) but does not state the treatment given. This category also applies when it cannot be decided whether the stated treatment resulted from the incident or was intensive (for example, transfusion and compression only, endoscopic removal of a foreign body, or debridement). It takes priority over "no intensive treatment". |

A large language model (Claude, Anthropic) prepared a draft judgment for each report from
the narrative. One author then read the narrative and confirmed or changed each draft. The
file holds the final judgments only.

In the analysis, `intensive` sets the treatment grade to intensive and `not_intensive` sets
it to a lower grade. Reports judged `undeterminable` keep an undetermined severity and are
left out of the main model.
