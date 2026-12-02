### One product, two drugs drawn

Each active Yasmin tablet holds **3 mg of drospirenone and 0.03 mg (30 mcg) of ethinyl estradiol**. A pack has 21 active tablets and 7 inert ones. Enter Yasmin in tablets: `tablet PO qd` at the start of the pack, `0 tablet PO qd` 21 days later to end the schedule, and `tablet PO qd` again 7 days after that.

Both components are drawn, [ethinyl estradiol](help:drugs/ethinylEstradiol) in pg/mL and [drospirenone](help:drugs/drospirenone) in ng/mL. Clicking either panel opens the dose dialog for Yasmin.

### The model

The models are the ones drawn for [Yaz](help:drugs/Yaz), from Reif and colleagues (2013, doi [10.1136/jfprhc-2012-100397](https://doi.org/10.1136/jfprhc-2012-100397)). Those were fitted in women taking 20 mcg of ethinyl estradiol. The models are linear, so 30 mcg gives curves 1.5 times higher.

### What to keep in mind

- **Ethinyl estradiol runs above the Yasmin label.** The model gives a steady-state AUC over a day of about 1190 pg·h/mL. The Yasmin label gives 346 to 485 across 13 cycles. [Yaz](help:drugs/Yaz) says why the model is used.
- **Drospirenone agrees with the label.** The label gives 827 to 968 ng·h/mL. The model gives 852.
- **Adherence.** The curves assume every tablet was taken on time ([cautions](help:cautions)).
