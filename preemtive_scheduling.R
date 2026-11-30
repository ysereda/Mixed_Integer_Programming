# Install model definition and optimization packages
#install.packages(c("ompr", "ompr.roi", "ROI", "ROI.plugin.glpk", "dplyr"))
library(ompr)
library(ompr.roi)
library(ROI)
library(ROI.plugin.glpk)
library(dplyr)
library(ggplot2)
# ==========================================
# 1. Synthetic Dataset (6 Jobs)
# ==========================================
n_jobs <- 6 # number of jobs to complete
T_horizon <- 24  # Total discrete time slots (e.g., hours)
R_cap <- 16      # Regular working capacity (slots 1..16 regular, 17..24 overtime)

jobs <- data.frame(
  job = 1:n_jobs,
  p   = c(4, 3, 5, 2, 4, 3),   # Processing time (in slots)
  r   = c(1, 2, 1, 5, 8, 10),  # Release time (earliest start slot)
  d   = c(8, 7, 14, 10, 18, 20), # Due date (target completion slot)
  w   = c(5, 8, 4, 10, 6, 7)   # Lateness penalty weight per slot late
)

c_ot <- 15 # Cost per unit of overtime used

# ==========================================
# 2. Build MILP Model
# Objective: minimize weighted tardiness + overtime cost.
# Assumptions:
# 1) One available machine.
# 2) Each job j takes an integer number of time slots, p[j].
# 3) Only one job can be processed at any time slot.
# 4) Preemptive scheduling: a job can be interrupted after any time slot.
# 5) Regular time slots t={1, ..., R_cap} are followed by overtime slots t={R_cap+1, ..., T_horizon}.
# 6) Jobs have individual weights w[j] for their tardiness L[j] >= c[j]-d[j], where c are the completion time slots, and d are the due time slots.
# 7) Overtime cost c_ot is the same for all jobs.

# ==========================================
model <- MIPModel() %>%
  
  # Decision Variables:
  # x[j, t] = 1 if job j is processed during time slot t, 0 otherwise
  add_variable(x[j, t], j = 1:n_jobs, t = 1:T_horizon, type = "binary") %>%
  
  # C[j] = completion time of job j
  add_variable(C[j], j = 1:n_jobs, type = "continuous", lb = 0) %>%
  
  # L[j] = tardiness / lateness of job j (max(0, C[j] - d[j]))
  add_variable(L[j], j = 1:n_jobs, type = "continuous", lb = 0) %>%
  
  # O[t] = 1 if overtime slot t (t > R_cap) is utilized, 0 otherwise
  add_variable(O[t], t = (R_cap + 1):T_horizon, type = "binary") %>%
  
  # Objective: Minimize total weighted lateness + total overtime cost
  set_objective(
    sum_expr(jobs$w[j] * L[j], j = 1:n_jobs) + 
      sum_expr(c_ot * O[t], t = (R_cap + 1):T_horizon),
    sense = "min"
  ) %>%
  
  # Constraint 1: Each job must receive its exact required processing time
  add_constraint(
    sum_expr(x[j, t], t = jobs$r[j]:T_horizon) == jobs$p[j],
    j = 1:n_jobs
  ) %>%
  
  # Constraint 2: No job can be processed before its release time
  add_constraint(
    x[j, t] == 0,
    j = 1:n_jobs, t = 1:T_horizon, t < jobs$r[j]
  ) %>%
  
  # Constraint 3: Single machine capacity (at most 1 job per time slot)
  add_constraint(
    sum_expr(x[j, t], j = 1:n_jobs) <= 1,
    t = 1:T_horizon
  ) %>%
  
  # Constraint 4: Link job processing slots to job completion time C[j]
  # If job j runs in slot t, completion time C[j] must be at least t
  add_constraint(
    C[j] >= t * x[j, t],
    j = 1:n_jobs, t = 1:T_horizon
  ) %>%
  
  # Constraint 5: Define lateness L[j] >= C[j] - d[j]
  add_constraint(
    L[j] >= C[j] - jobs$d[j],
    j = 1:n_jobs
  ) %>%
  
  # Constraint 6: Trigger overtime indicator O[t] if a job runs after R_cap
  add_constraint(
    sum_expr(x[j, t], j = 1:n_jobs) <= O[t],
    t = (R_cap + 1):T_horizon
  )

# ==========================================
# 3. Solve & Extract Results
# ==========================================
result <- solve_model(model, with_ROI(solver = "glpk", verbose = TRUE, tm_limit=28800))
# Time limit in milliseconds

cat("\nSolver Status:", solver_status(result), "\n")
cat("Optimal Objective Value:", objective_value(result), "\n\n")

# Extract Job-Level Summary (Completion & Lateness)
job_summary <- get_solution(result, C[j]) %>%
  rename(Completion = value) %>%
  left_join(get_solution(result, L[j]) %>% rename(Lateness = value), by = "j") %>%
  left_join(jobs, by = c("j" = "job")) %>%
  select(Job = j, Release = r, Duration = p, Due = d, Completion, Lateness, Weight = w)

print(job_summary)

# Extract Active Schedule (Preemptive Gantt Data)
schedule <- get_solution(result, x[j, t]) %>%
  filter(value > 0.5) %>%
  arrange(t) %>%
  mutate(Shift = ifelse(t <= R_cap, "Regular", "Overtime")) %>%
  select(Time_Slot = t, Shift, Job = j)

print(schedule)


# ==========================================
# 4. Gantt chart
# ==========================================

# 4.1. Prepare Schedule & Job Window Data
# Group consecutive time slots for the same job & shift into continuous bars
gantt_bars <- schedule %>%
  arrange(Job, Time_Slot) %>%
  group_by(Job) %>%
  mutate(
    # Start a new block if there's a gap in time slots or a switch from Regular to Overtime
    block_id = cumsum(
      c(TRUE, diff(Time_Slot) > 1 | Shift[-1] != Shift[-n()])
    )
  ) %>%
  group_by(Job, Shift, block_id) %>%
  summarise(
    start = min(Time_Slot) - 1, # Convert 1-indexed slot to continuous [t-1, t] interval
    end   = max(Time_Slot),
    .groups = "drop"
  ) %>%
  mutate(Job_Label = factor(paste("Job", Job), levels = rev(paste("Job", sort(unique(jobs$job))))))

# Prepare release time (r) and due date (d) markers for all jobs
job_markers <- jobs %>%
  mutate(
    Job_Label = factor(paste("Job", job), levels = rev(paste("Job", sort(unique(jobs$job))))),
    release_x = r - 1, # Start of release slot
    due_x     = d      # End of due slot
  )

# 4.2. Plot Preemptive Gantt Chart
# ==========================================
ggplot() +
  # Shaded background region for Overtime hours
  annotate(
    "rect",
    xmin = R_cap, xmax = max(gantt_bars$end, job_markers$due_x) + 1,
    ymin = -Inf, ymax = Inf,
    fill = "#FFF3E0", alpha = 0.6
  ) +
  
  # Subtle horizontal window showing [Release Time, Due Date] per job
  geom_segment(
    data = job_markers,
    aes(x = release_x, xend = due_x, y = Job_Label, yend = Job_Label),
    color = "gray80", linewidth = 4, alpha = 0.5
  ) +
  
  # Active machine processing blocks (Regular vs. Overtime)
  geom_rect(
    data = gantt_bars,
    aes(
      xmin = start, xmax = end,
      ymin = as.numeric(Job_Label) - 0.32,
      ymax = as.numeric(Job_Label) + 0.32,
      fill = Shift
    ),
    color = "white", linewidth = 0.4
  ) +
  
  # Release time markers (Green Triangles)
  geom_point(
    data = job_markers,
    aes(x = release_x, y = Job_Label, shape = "Release Time"),
    color = "#2E7D32", fill = "#2E7D32", size = 3
  ) +
  
  # Due date markers (Red Diamonds)
  geom_point(
    data = job_markers,
    aes(x = due_x, y = Job_Label, shape = "Due Date"),
    color = "#C62828", fill = "#C62828", size = 3
  ) +
  
  # Vertical threshold line marking start of Overtime
  geom_vline(xintercept = R_cap, linetype = "dashed", color = "#E65100", linewidth = 0.8) +
  annotate(
    "text", x = R_cap + 0.3, y = length(unique(jobs$job)) + 0.45,
    label = "Overtime Starts", color = "#E65100", hjust = 0, size = 3.5, fontface = "bold"
  ) +
  
  # Styling & Scales
  scale_fill_manual(
    name = "Shift Type",
    values = c("Regular" = "#1976D2", "Overtime" = "#FB8C00")
  ) +
  scale_shape_manual(
    name = "Job Milestones",
    values = c("Release Time" = 17, "Due Date" = 18)
  ) +
  scale_x_continuous(breaks = seq(0, max(gantt_bars$end, job_markers$due_x) + 1, by = 2)) +
  labs(
    title = "Single-Machine Preemptive Schedule",
    subtitle = "Segmented bars indicate job preemption; gray bands show [Release, Due] windows",
    x = "Time (Slots / Hours)",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

