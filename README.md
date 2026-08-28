# Code for concordance analysis

Creates an HTML-report with various stats to compare how well [TwiMM](https://github.com/clinical-genomics-uppsala/TwiMM) agrees with FISH.

Input data should look like this:

```csv
FISH,TwiMM
1,0
0,0
```
where each row corresponds to one sample and shows whether variants (any or specific) were detected by the methods (1) or not (0).
