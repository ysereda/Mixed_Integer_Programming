# Pre-Emptive Job Scheduling Problem
# Objective: minimize weighted tardiness + overtime cost.
# Assumptions:
# 1) One available machine.
# 2) Each job j takes an integer number of time slots, p[j].
# 3) Only one job can be processed at any time slot.
# 4) Preemptive scheduling: a job can be interrupted after any time slot.
# 5) Regular time slots t={1, ..., R_cap} are followed by overtime slots t={R_cap+1, ..., T_horizon}.
# 6) Jobs have individual weights w[j] for their tardiness L[j] >= c[j]-d[j], where c are the completion time slots, and d are the due time slots.
# 7) Overtime cost c_ot is the same for all jobs.

# Install model definition and optimization packages
#install.packages(c("ompr", "ompr.roi", "ROI", "ROI.plugin.glpk", "dplyr", "curl"))
# Ctrl + Shift + F10 to restart
library(curl)
library(ompr)
library(ompr.roi)
library(ROI)
library(ROI.plugin.glpk)
library(dplyr)
library(ggplot2)

# ==========================================
# 1. Synthetic Dataset (Manual, or Retrieve & Adapt a JSPLIB Multi-Machine Instance)
# ==========================================

# ==========================================
# Option A: Manual Input
n_jobs <- 6 # number of jobs to complete
T_horizon <- 24  # Total discrete time slots (e.g., hours)
R_cap <- 16      # Regular working capacity (slots 1..R_cap regular, R_cap+1..T_horizon overtime)

jobs <- data.frame(
  job = 1:n_jobs,
  r   = c(1, 2, 1, 5, 8, 10),  # Release time (earliest start slot)
  p   = c(4, 3, 5, 2, 4, 3),   # Processing time (in slots)
  d   = c(8, 7, 14, 10, 18, 20), # Due date (target completion slot)
  w   = c(5, 8, 4, 10, 6, 7)   # Lateness penalty weight per slot late
)

c_ot <- 15 # Cost per unit of overtime used
# ==========================================
# Option B: Use JSPLIB instance

# Retrieve & Parse JSPLIB into a `jobs` data.frame
# Use first operation processing time, total processing time, or Machine 0 processing time.
fetch_jsplib_jobs <- function(
    instance_name = "ft06",
    duration_type = c("first_op", "total", "machine_0"),
    tightness = 1.8,
    seed = 42
) {
  duration_type <- match.arg(duration_type)
  set.seed(seed)
  
  # Construct full raw GitHub URL
  url <- paste0(
    "https://raw.githubusercontent.com/tamy0612/JSPLIB/refs/heads/master/instances/",
    instance_name
  )
  
  # Fetch lines safely via curl
  con <- curl(url)
  on.exit(close(con))
  raw_lines <- readLines(con, warn = FALSE)
  
  # Filter out comments and blank lines
  data_lines <- raw_lines[!grepl("^\\s*#", raw_lines) & nzchar(trimws(raw_lines))]
  
  # Parse header: number of jobs
  header <- scan(text = data_lines[1], what = integer(), quiet = TRUE)
  n_jobs <- header[1]
  
  # Extract processing durations per job
  p_vec <- numeric(n_jobs)
  
  for (j in 1:n_jobs) {
    vals <- scan(text = data_lines[j + 1], what = integer(), quiet = TRUE)
    machines  <- vals[seq(1, length(vals), by = 2)]
    durations <- vals[seq(2, length(vals), by = 2)]
    
    p_vec[j] <- switch(
      duration_type,
      "first_op"  = durations[1],
      "total"     = sum(durations),
      "machine_0" = sum(durations[machines == 0])
    )
  }
  
  # Derive single-machine scheduling parameters (r, d, w)
  r_vec <- sample(1:max(3, round(sum(p_vec) * 0.2)), n_jobs, replace = TRUE)
  d_vec <- r_vec + round(p_vec * tightness)
  w_vec <- sample(1:10, n_jobs, replace = TRUE)
  
  # Return data.frame matching your MILP script
  data.frame(
    n_jobs = n_jobs,
    job = 1:n_jobs,
    r   = r_vec,
    p   = p_vec,
    d   = d_vec,
    w   = w_vec
  )
}

# 1. Retrieve JSPLIB Dataset (e.g., "ft06")
set.seed(42) # For reproducible weights/release offsets
jobs <- fetch_jsplib_jobs("ft06", "first_op") #Options: "first_op", "total", "machine_0"
# "first_op": Use the first operation's processing time (keeps T_horizon small for MILP)
# "total":    Use aggregate job work
n_jobs <- nrow(jobs)

# Set horizon and regular capacity proportional to total workload
T_horizon <- max(max(jobs$d) + 5, sum(jobs$p) + max(jobs$r))
R_cap     <- round(T_horizon * 0.70) # 70% regular shift, 30% overtime (slots 1..R_cap regular, R_cap+1..T_horizon overtime)
c_ot      <- 15

print(jobs)

# ==========================================
# Option C: Benchmark instances for the preemptive single machine scheduling of equal-length jobs minimizing the TWT objective function
# [Artem Fomin, "Benchmark instances for the preemptive single machine scheduling of equal-length jobs minimizing Total Weighted Tardiness", https://data.mendeley.com/datasets/pdkr3nmt2h/3  DOI: 10.17632/pdkr3nmt2h.3]
# Format:
# n - number of jobs [10, 350]
# p - common processing time [2, 20]
# r[j] - release date of each job: uniform distribution U[1, p*(n-6)]
# d[j] - due date of each job: U[r[j] + p, p*(n-5)]
# w[j] - weight (priority) of each job: U[1,30]
# instances/Benchmark_twt_small
parse_scheduling_fomin <- function(file_path) {
  # Read non-empty, non-comment lines
  lines <- readLines(file_path, warn = FALSE)
  lines <- lines[!grepl("^\\s*#", lines) & nzchar(trimws(lines))]
  
  # Extract the single integers from the first two rows
  n_jobs   <- as.integer(trimws(lines[1]))
  p_same <- as.integer(trimws(lines[2])) # Second single-integer row (e.g., T_horizon or R_cap)
  
  # Parse the remaining job rows into a matrix (n_jobs x 4)
  job_lines <- lines[3:(2 + n_jobs)]
  mat <- do.call(rbind, lapply(job_lines, function(line) {
    scan(text = line, what = integer(), quiet = TRUE)
  }))

  # Construct the exact requested data.frame
  data.frame(
    job    = 1:n_jobs,
    r      = mat[1, ],
    p      = p_same,
    d      = mat[2, ],
    w      = mat[3, ]
  )
}

fn = "C:/Sereda/Job/tutoring/varsitytutors/R/VictoriaZ/preemptive_scheduling/instances/Benchmark_twt_small/100x2/0.txt"
jobs <- parse_scheduling_fomin(fn)
print(jobs)

n_jobs <- nrow(jobs)

# Compute the minimum feasible completion time (earliest makespan)
# Sort jobs by release time to track cumulative machine idle + processing time
ord <- order(jobs$r) # job numbers in ascending release date
curr_time <- 1
for (i in ord) {
  curr_time <- max(curr_time, jobs$r[i]) + jobs$p[i]
}
min_feasible_T <- curr_time - 1  # Subtract 1 because curr_time is the next free slot
T_horizon <- max(curr_time, max(jobs$d)) + ceiling(0.2 * sum(jobs$p))

# Define regular shift cutoff and overtime cost
R_cap <- min(T_horizon - 1, round(T_horizon * 0.70))
c_ot  <- round(mean(jobs$w) * 2.5)
cat(sprintf("Loaded %d jobs | T_horizon = %d | R_cap = %d | c_ot = %d\n",
            n_jobs, T_horizon, R_cap, c_ot))
# ==========================================
# Option D:
# OR-Tools Library of Single-Machine Preemptive Scheduling Instances
# Show R code for retrieving a OR-Tools instance of preemptive scheduling on single machine where only one job can be executed at each time slot.

# ==========================================
# 2. Build MILP Model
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
    #sum_expr(x[j, t], j = 1:n_jobs) <= O[t],
    sum_expr(x[j, t], j = 1:n_jobs) = O[t],
    t = (R_cap + 1):T_horizon
  )

# ==========================================
# 3. Solve & Extract Results
# ==========================================
result <- solve_model(model, with_ROI(solver = "glpk", verbose = TRUE, tm_limit=3600e3)) # Time limit in milliseconds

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
png(filename=paste0("SMPS.", objective_value(result), ".png"), width=2400, height=1600) # Change plot size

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
    subtitle = paste("z =", objective_value(result),"  Segmented bars indicate job preemption; gray bands show [Release, Due] windows"),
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
dev.off()

# References
# F. Jaramillo, M. Erkoc, Minimizing total weighted tardiness and overtime costs for single machine preemptive scheduling. Comput. Ind. Eng. 107, 109–119 (2017). https://doi.org/10.1016/j.cie.2017.03.012
# F. Jaramillo, B. Keles, M. Erkoc, Modeling single machine preemptive scheduling problems for computational efficiency. Ann. Oper. Res. 285, 197–222 (2020). https://doi.org/10.1007/s10479-019-03298-9
# J. Kanet, X. Li, A weighted modified due date rule for sequencing to minimize weighted tardiness. J. Schedul. 7, 261–276 (2004). https://doi.org/10.1023/B:JOSH.0000031421.64 487.95
# A.A. Lazarev, D.I. Arkhipov, F. Werner, Scheduling jobs with equal processing times on a single machine: minimizing maximum lateness and makespan. Optim. Lett. 11, 165–167 (2017). https://doi.org/10.1007/s11590-016-1003-y
# Z. Tian, C.T. Ng, T.C.E. Cheng, An o(n2) algorithm for scheduling equal-length preemptive jobs on a single machine to minimize total tardiness. J. Schedul. 9, 343–364 (2006). https://doi.org/10.1007/s10951-006-7039-6
# J.M. van den Akker, G. Diepen, J.A. Hoogeveen, Minimizing total weighted tardiness on a single machine with release dates and equal-length jobs. J. Schedul. 13, 561–576 (2010). https://doi.org/10.1007/s10951-010-0181-1
# J. Yuan, R. Chen, R. He, Preemptive scheduling to minimize total weighted late work and weighted number of tardy jobs. Comput. Ind. Eng. 167, 107969 (2022)

