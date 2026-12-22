# Endoscopy capacity planning with mixed-integer linear programming (MILP)
#
# Run from the repository root:
#   Rscript R/capacity_planning.R
#
# Decides how to set up 10 procedure rooms in each of 26 weeks so that all
# demand is met at the lowest cost, then compares two operating policies.

library(ompr)
library(ompr.roi)
library(ROI.plugin.highs)
library(dplyr)
library(tidyr)
library(ggplot2)

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# ---- 1. Inputs ---------------------------------------------------------------

W <- 26   # weeks
R <- 10   # rooms: 1-3 small, 4-7 medium, 8-10 large

# Procedure hours needed each week
demand_diag  <- c(230,235,225,230,240,245,280,295,300,285,240,235,230,
                  225,230,235,240,245,250,245,240,235,230,230,235,230)
demand_thera <- c(145,145,150,150,155,160,168,176,182,188,190,192,188,
                  195,187,182,178,172,168,165,162,158,155,152,150,148)

# Clinician hours available each week
clinicians   <- c(520,515,525,520,530,525,490,480,485,500,510,515,520,
                  525,530,525,520,480,470,475,500,510,515,520,525,530)

# Bays per room in each mode
bays_diag  <- rep(c(2, 4, 6), times = c(3, 4, 3))
bays_thera <- rep(c(1, 2, 4), times = c(3, 4, 3))

# Costs per room, in cost units (the case study uses a fictitious currency)
setup_cost  <- rep(c(15000, 20000, 25000), times = c(3, 4, 3))
hourly_cost <- rep(c(180, 200, 220),       times = c(3, 4, 3))

# ---- 2. Model ----------------------------------------------------------------

# hours_per_week: weekly operating hours of one bay
# pay_for: "capacity" = pay for every hour a room is open
#          "used"     = pay only for procedure hours delivered
solve_plan <- function(hours_per_week, pay_for = c("capacity", "used")) {
  pay_for   <- match.arg(pay_for)
  cap_diag  <- bays_diag  * hours_per_week
  cap_thera <- bays_thera * hours_per_week

  model <- MIPModel() %>%
    # Room r is in diagnostic / therapeutic mode in week w
    add_variable(x_d[r, w], r = 1:R, w = 1:W, type = "binary") %>%
    add_variable(x_t[r, w], r = 1:R, w = 1:W, type = "binary") %>%
    # Room r is newly opened in week w, so its setup cost is paid
    add_variable(z[r, w], r = 1:R, w = 1:W, type = "binary") %>%
    # Hours of each procedure type done in room r in week w
    add_variable(h_d[r, w], r = 1:R, w = 1:W, lb = 0) %>%
    add_variable(h_t[r, w], r = 1:R, w = 1:W, lb = 0)

  # Objective: running cost + setup cost
  if (pay_for == "capacity") {
    model <- model %>% set_objective(sum_expr(
      hourly_cost[r] * (cap_diag[r] * x_d[r, w] + cap_thera[r] * x_t[r, w]) +
        setup_cost[r] * z[r, w], r = 1:R, w = 1:W), "min")
  } else {
    model <- model %>% set_objective(sum_expr(
      hourly_cost[r] * (h_d[r, w] + h_t[r, w]) +
        setup_cost[r] * z[r, w], r = 1:R, w = 1:W), "min")
  }

  model <- model %>%
    # One mode at most per room per week
    add_constraint(x_d[r, w] + x_t[r, w] <= 1, r = 1:R, w = 1:W) %>%
    # Therapeutic work only in therapeutic rooms
    add_constraint(h_t[r, w] <= cap_thera[r] * x_t[r, w],
                   r = 1:R, w = 1:W) %>%
    # Total work fits the room. Diagnostic work may use either mode.
    add_constraint(h_d[r, w] + h_t[r, w] <=
                     cap_diag[r] * x_d[r, w] + cap_thera[r] * x_t[r, w],
                   r = 1:R, w = 1:W) %>%
    # Meet all demand each week
    add_constraint(sum_expr(h_d[r, w], r = 1:R) == demand_diag[w],  w = 1:W) %>%
    add_constraint(sum_expr(h_t[r, w], r = 1:R) == demand_thera[w], w = 1:W) %>%
    # Stay within clinician hours
    add_constraint(sum_expr(h_d[r, w] + h_t[r, w], r = 1:R) <= clinicians[w],
                   w = 1:W) %>%
    # Setup cost when a room goes from closed to open. Switching mode is free.
    add_constraint(z[r, 1] >= x_d[r, 1] + x_t[r, 1], r = 1:R) %>%
    add_constraint(z[r, w] >= (x_d[r, w] + x_t[r, w]) -
                     (x_d[r, w - 1] + x_t[r, w - 1]), r = 1:R, w = 2:W)

  result <- solve_model(model, with_ROI(solver = "highs", verbose = TRUE))

  get <- function(expr, name) {
    out <- expr
    names(out)[names(out) == "value"] <- name
    select(out, r, w, all_of(name))
  }
  plan <- get(get_solution(result, x_d[r, w]), "x_d") %>%
    left_join(get(get_solution(result, x_t[r, w]), "x_t"), by = c("r", "w")) %>%
    left_join(get(get_solution(result, z[r, w]),   "z"),   by = c("r", "w")) %>%
    left_join(get(get_solution(result, h_d[r, w]), "h_d"), by = c("r", "w")) %>%
    left_join(get(get_solution(result, h_t[r, w]), "h_t"), by = c("r", "w")) %>%
    mutate(across(c(x_d, x_t, z), round),
           mode     = case_when(x_d == 1 ~ "Diagnostic",
                                x_t == 1 ~ "Therapeutic",
                                TRUE     ~ "Not used"),
           capacity = cap_diag[r] * x_d + cap_thera[r] * x_t,
           setup    = setup_cost[r] * z,
           running  = hourly_cost[r] *
             (if (pay_for == "capacity") capacity else h_d + h_t)) %>%
    arrange(w, r)

  # Independent check that the plan is feasible
  weekly <- plan %>% group_by(w) %>%
    summarise(d = sum(h_d), t = sum(h_t), .groups = "drop")
  stopifnot(result$status %in% c("optimal", "success"),
            all(abs(weekly$d - demand_diag)  < 1e-4),
            all(abs(weekly$t - demand_thera) < 1e-4),
            all(weekly$d + weekly$t <= clinicians + 1e-4),
            all(plan$h_d + plan$h_t <= plan$capacity + 1e-4),
            all(plan$h_t[plan$mode != "Therapeutic"] < 1e-4))
  plan
}

# ---- 3. Solve both policies --------------------------------------------------

current     <- solve_plan(hours_per_week = 6 * 5, pay_for = "capacity")
alternative <- solve_plan(hours_per_week = 8 * 6, pay_for = "used")

costs <- bind_rows(`Current policy` = current,
                   `Alternative policy` = alternative, .id = "policy") %>%
  group_by(policy) %>%
  summarise(setup_cost = sum(setup), running_cost = sum(running),
            total_cost = setup_cost + running_cost, .groups = "drop") %>%
  arrange(desc(total_cost))

use <- current %>%
  group_by(w) %>%
  summarise(diagnostic = sum(h_d), therapeutic = sum(h_t),
            unused = sum(capacity) - diagnostic - therapeutic,
            open = sum(capacity), .groups = "drop")

print(as.data.frame(costs))
cat("Average weekly share of open capacity (%):\n")
print(round(100 * colMeans(use[c("diagnostic", "therapeutic", "unused")] /
                             use$open), 1))

write.csv(costs, "results/cost_comparison.csv", row.names = FALSE)
write.csv(current %>% transmute(week = w, room = r, mode,
                                diagnostic_hours = round(h_d, 2),
                                therapeutic_hours = round(h_t, 2),
                                capacity_hours = capacity),
          "results/room_plan_current_policy.csv", row.names = FALSE)

# ---- 4. Figures --------------------------------------------------------------

blue <- "#2a78d6"; orange <- "#eb6834"; grey <- "#dcdbd5"
ink <- "#0b0b0b"; muted <- "#52514e"
theme_set(theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), legend.position = "top",
        legend.justification = "left", plot.title.position = "plot",
        plot.title = element_text(face = "bold", colour = ink),
        plot.subtitle = element_text(colour = muted),
        axis.text = element_text(colour = muted),
        axis.title = element_text(colour = muted),
        plot.background = element_rect(fill = "white", colour = NA)))

size <- rep(c("small", "medium", "large"), times = c(3, 4, 3))
p1 <- current %>%
  mutate(room = factor(r, levels = R:1, labels = paste0(R:1, " (", rev(size), ")")),
         mode = factor(mode, levels = c("Diagnostic", "Therapeutic", "Not used"))) %>%
  ggplot(aes(w, room, fill = mode)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_manual(values = c(Diagnostic = blue, Therapeutic = orange,
                               `Not used` = grey), name = NULL, drop = FALSE) +
  scale_x_continuous(breaks = seq(1, 26, 5), expand = c(0, 0)) +
  labs(title = "Optimal room plan over 26 weeks",
       subtitle = "Mode of each procedure room in each week, current policy",
       x = "Week", y = "Room") +
  theme(panel.grid = element_blank())
ggsave("figures/room_plan.png", p1, width = 8.5, height = 4.8, dpi = 150)

p2 <- use %>%
  select(-open) %>%
  pivot_longer(-w, names_to = "type", values_to = "hours") %>%
  mutate(type = factor(type, levels = c("unused", "therapeutic", "diagnostic"),
                       labels = c("Unused", "Therapeutic", "Diagnostic"))) %>%
  ggplot(aes(w, hours, fill = type)) +
  geom_col(width = 0.75, colour = "white", linewidth = 0.4) +
  scale_fill_manual(values = c(Diagnostic = blue, Therapeutic = orange,
                               Unused = "#a3a29b"), name = NULL,
                    breaks = c("Diagnostic", "Therapeutic", "Unused")) +
  scale_x_continuous(breaks = seq(1, 26, 5)) +
  labs(title = "Nearly all open capacity is used",
       subtitle = "Procedure hours per week, current policy",
       x = "Week", y = "Hours")
ggsave("figures/capacity_use.png", p2, width = 8.5, height = 4.4, dpi = 150)
