### One product, two drugs drawn

Each active Yaz tablet holds **3 mg of drospirenone and 0.02 mg (20 mcg) of ethinyl estradiol**. A pack has 24 active tablets and 4 inert ones. Enter Yaz in tablets: `tablet PO qd` at the start of the pack gives one tablet a day until the end of the plot. To show the inert days, enter `0 tablet PO qd` 24 days later, which ends the schedule, and `tablet PO qd` again 4 days after that to start the next pack.

Both components have an effect of their own, so both are drawn, each in its own panel: [ethinyl estradiol](help:drugs/ethinylEstradiol) in pg/mL and [drospirenone](help:drugs/drospirenone) in ng/mL. Clicking either panel opens the dose dialog for Yaz. [Yasmin](help:drugs/Yasmin) holds the same drospirenone with 30 mcg of ethinyl estradiol.

### The model

Both components are from one study: Reif and colleagues (2013, *J Fam Plann Reprod Health Care* 39:e1, doi [10.1136/jfprhc-2012-100397](https://doi.org/10.1136/jfprhc-2012-100397)), about 1100 healthy young women taking Yaz in a Phase III trial. Weight changes both clearances and age changes ethinyl estradiol's. The component pages give the parameters.

### What to keep in mind

- **Ethinyl estradiol runs about three times the Yaz label.** At steady state the model gives an ethinyl estradiol AUC over a day of 790 pg·h/mL. The Yaz label gives 220. Other sources at the same 20 mcg dose agree with the model rather than the Yaz label: the Alesse label gives 776 and a GC-MS study gives 596. The Yasmin label gives 461 at 30 mcg, which is 307 at 20 mcg. The model is used as published because it is the larger and later study of the same product. The source's authors could not explain the difference from their own earlier studies either. Ethinyl estradiol concentrations vary widely between people and between studies.
- **Drospirenone agrees with the label.** The label gives a steady-state AUC of 763 ng·h/mL and a peak of 70 ng/mL. The model gives 852 and 67.
- **No effect is drawn.** Ovulation is suppressed by both drugs together, and no concentration has been established that marks contraceptive protection.
- **Adherence.** The curves assume every tablet was taken on time. A missed tablet lowers the concentrations and the protection ([cautions](help:cautions)).
