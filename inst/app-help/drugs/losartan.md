### The model

Losartan blocks the angiotensin II receptor, and its carboxylic acid metabolite, [EXP3174](help:drugs/EXP3174), does most of the blocking (the label). The model draws both.

The source is Lo and colleagues' study of healthy young men given intravenous losartan, intravenous EXP3174 and oral losartan (*Clin Pharmacol Ther* 1995;58:641-9, doi [10.1016/0009-9236(95)90020-9](https://doi.org/10.1016/0009-9236(95)90020-9)). Lo analysed his data without a model. For each intravenous dose he printed a clearance, a steady-state volume and a terminal half-life. Two compartments need a fourth number, and until now stanpumpR recorded losartan as impossible to build from Lo's paper.

The fourth number is in the FDA's 1995 review of Cozaar (NDA 020386): the concentration at the end of each 20-minute infusion. It is printed for three intravenous losartan doses (10 and 40 mg in one study, about 26 mg in Lo's own) and four EXP3174 doses. Each dose closes a two-compartment model on its own, and the doses agree. The model is the closure at their mean:

- **Losartan:** central volume 7.2 L, peripheral volume 28.0 L, clearance 34.1 L/h, intercompartmental clearance 10.8 L/h. Its distribution half-life is under 7 minutes.
- **EXP3174:** central volume 4.1 L, peripheral volume 7.6 L, clearance 3.0 L/h, intercompartmental clearance 1.2 L/h.

### The tablet

A third of a tablet reaches the circulation as losartan: 32.6%, Lo's tablet, the label's "approximately 33%". Absorption starts 13 minutes after the dose and then runs at 0.64 per hour. Those two numbers were fitted to Lo's mean losartan curve after a 50 mg tablet (his Figure 1). Losartan leaves its central volume so fast that its plasma curve follows the absorption rate itself, so it is the delayed start, not a slow absorption, that puts the peak near an hour.

### EXP3174

Lo measured that 14.3% of the losartan reaching the circulation becomes EXP3174, and that a further 8.0% of an oral dose is converted before it gets there. Losartan is oxidised to EXP3174 through an aldehyde intermediate. The model carries that step as one transit compartment at 0.256 per hour (mean 3.9 hours), fitted to Lo's mean EXP3174 curve. Without it EXP3174 could not peak hours after the losartan had gone, as it does after an intravenous dose.

### What is plotted

Losartan and EXP3174 in plasma, in ng/mL: losartan as its potassium salt (the dose and Lo's assay standard), EXP3174 as the free acid. There is no band: losartan is dosed to blood pressure, and no therapeutic range is established for either moiety.

### Checks

After a 50 mg tablet the model's losartan peaks at 182 ng/mL at 39 minutes, with an area of 478 ng·h/mL. Lo's mean curve reaches about 175 ng/mL between 30 and 90 minutes, and his area is 476, which the fit was not given. EXP3174 peaks at 183 ng/mL at 4.3 hours, with an area of 1998 ng·h/mL. Lo's mean curve peaks at about 215 at 4 hours, and his area is 1915. Lo's means of each man's own peak are higher (296 and 249 ng/mL), as such means always are.

At 50 mg daily for a week, the label's hypertensive adults had peaks of 224 and 212 ng/mL and areas over a day of 442 and 1685 ng·h/mL. The model gives 182 and 193 ng/mL, and 478 and 1999 ng·h/mL.

After an intravenous dose, the model's EXP3174 peaks at 2.6 hours, earlier than the 2.6 to 4 hours the review reports. One transit compartment does not carry all of the delay. Losartan is given by mouth, where the EXP3174 curve was fitted.

### What is not included

- **Kidneys:** the label reports 50% to 90% higher concentrations and areas of both moieties in mild and moderate renal impairment. It gives no relation to creatinine clearance, so the model has no renal term.
- **Women:** losartan concentrations were about twice as high in women with hypertension (EXP3174 was similar). The sources studied only men.
- **Liver:** in cirrhosis, losartan was 5 times and EXP3174 1.7 times higher.
- **CYP2C9:** the label names CYP2C9 and CYP3A4 in losartan's conversion. Genotype is reported by group without a model, so the **CYP 2C9** field does not change the curve.

The sources were healthy men in their twenties, so for other patients the curve is scaled only by fat-free mass. Blood pressure is not plotted. See [Antihypertensive models](help:models/antihypertensives).
