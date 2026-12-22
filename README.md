# Endoscopy capacity planning with optimisation

A hospital has 10 procedure rooms and 26 weeks of endoscopy demand to meet. Which rooms should it open each week, and for which type of procedure? This project answers that with a mixed-integer linear programming (MILP) model that finds the lowest-cost plan.

**Tools:** R (ompr, HiGHS solver, dplyr, ggplot2)
**Methods:** MILP, capacity planning, cost optimisation, scenario comparison

## Key results

- The best plan meets all demand for **2,265,600 cost units**. The solver proved this is within 0.00883% of the best possible cost.
- Open rooms are well used: on average, only **2.5%** of open capacity is left empty.
- The plan relies on small and medium rooms. Two of the three large rooms are never opened, and the third is used for only two weeks at peak demand.
- A second policy, with longer opening hours and payment only for hours used, costs **2,116,280**. That is **149,320 less** over the 26 weeks.

![Room plan](figures/room_plan.png)

## The problem

Each week, every room is in one of three modes: diagnostic, therapeutic or not used.

- **Demand:** all diagnostic and therapeutic hours must be delivered every week.
- **Rooms:** therapeutic rooms can do both types of work. Diagnostic rooms can only do diagnostic work, but they have more bays.
- **Staff:** total hours cannot go above the clinician hours available that week.
- **Costs:** opening a room has a one-time setup cost, and open rooms have an hourly running cost.

The hard part is the trade-off. Keeping a room open avoids paying the setup cost again, but the hospital pays for its hours even when it is empty.

This is a teaching case with a made-up hospital and a fictitious currency, so costs are shown in "cost units".

## The model

For each room and week, the model makes three yes/no decisions (diagnostic mode, therapeutic mode, newly opened) and sets the hours of each procedure type. It minimises running cost plus setup cost.

After solving, the script checks the plan again: demand is met, clinician hours are not exceeded, and no room is over capacity.

## Comparing two policies

| | Current policy | Alternative policy |
|---|---|---|
| Opening hours | 6 hours, 5 days | 8 hours, 6 days |
| Hospital pays for | All open hours | Only hours used |
| Setup cost | 150,000 | 105,000 |
| Running cost | 2,115,600 | 2,011,280 |
| **Total cost** | **2,265,600** | **2,116,280** |

The alternative is cheaper, but it needs evening or weekend working and a different payment agreement. The current policy is easier to put in place.

![Capacity use](figures/capacity_use.png)

## Limitations

- Demand is treated as known. Real demand changes, so a real plan would need spare capacity.
- The alternative policy changes two things at once, so its saving should not be credited to longer hours alone.
- It assumes the hourly rate stays the same for longer days and weekend work. In practice, staff may cost more.
- Several plans can have the same lowest cost, so another solver version may show a different room pattern.

## Run it

```r
install.packages(c("ompr", "ompr.roi", "ROI.plugin.highs", "dplyr", "tidyr", "ggplot2"))
```

```bash
Rscript R/capacity_planning.R
```

All inputs are in the script. It can take several minutes to solve. Tables are saved in `results/` and charts in `figures/`.

## About this project

I completed this as individual coursework for Data-Driven Decision-Making, part of my MSc Business Analytics at Queen's University Belfast (2026). I later tidied the code for this repository. The costs match my submitted report.

**AI use:** For the coursework, I used ChatGPT to help with the results table and chart code. I used Claude to restructure the code for this repository and draft this README.
