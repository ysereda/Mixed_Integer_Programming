# Classical non-flexible Job Shop Scheduling Problem (JSSP) with Non-preemptive Scheduling
# Objective: finish all jobs on all machines ASAP.
# File Structure Breakdown
# • Header Line. The first non-comment line contains two integers, n and m, representing the total number of jobs and the total number of machines, respectively. (Note: Some files may start with # comment lines at the top before the header).
# • Job Lines. There are n subsequent lines, where line \(i\) (from \(0\) to \(n-1\)) defines the complete routing and workload for Job \(i\).
# • Operation Pairs. Each job line contains m pairs of integers (\(2m\) numbers total on that line). In the classical non-flexible JSSP, every job must visit each of the m machines exactly once, which is why there are always m pairs per job.

# Meaning of the Value Pair (machine_id, processing_time):
# For the \(k\)-th pair on a job's line (where \(k = 0, 1, \dots, m-1\)):
# 1. First Value (machine_id). A 0-indexed integer (ranging from 0 to m - 1) specifying the exact machine required to execute this operation.
# 2. Second Value (processing_time). A positive integer specifying the duration (or processing time) that the job must spend on that assigned machine.

# Crucial Implicit Rules (Precedence & Constraints):
# • Strict Precedence Order. The left-to-right order of the pairs on a line dictates the technological routing (precedence constraints) of the job. Operation \(k+1\) cannot begin until Operation \(k\) has completely finished.
# • Non-Preemptive Execution. Once an operation starts on its assigned machine, it must run continuously for its entire processing_time without interruption.
# • Machine Disjunctive Constraint. Each machine can process at most one operation at any given time.

# Concrete Example
# Consider a small \(3 \times 3\) instance (\(3\) jobs, \(3\) machines):
#3 3
#0 3  1 2  2 2
#0 2  2 1  1 4
#1 4  2 3  0 1

# • Line 1 (3 3). There are \(3\) jobs (Job 0, Job 1, Job 2) and \(3\) machines (Machine 0, Machine 1, Machine 2).

# • Line 2 (0 3  1 2  2 2 — Job 0).
#	• First, it runs on Machine 0 for 3 time units.
#	• Second, it runs on Machine 1 for 2 time units.
#	• Third, it runs on Machine 2 for 2 time units.

# • Line 3 (0 2  2 1  1 4 — Job 1).
#	• First, it runs on Machine 0 for 2 time units.
#	• Second, it runs on Machine 2 for 1 time unit.
#	• Third, it runs on Machine 1 for 4 time units.
# ...

#install.packages(c("highs", "ROI.plugin.highs"))

library(ompr)
library(ompr.roi)
#library(ROI.plugin.glpk)
library(ROI.plugin.highs)
library(dplyr)
library(ggplot2)

# 1. Standard JSPLIB Format Parser
parse_jsplib <- function(text_lines) {
  # Remove comment lines starting with '#' and empty lines
  clean_lines <- trimws(text_lines[!grepl("^\\s*#|^\\s*$", text_lines)])
  
  # Parse header: n (jobs) and m (machines)
  header <- as.integer(strsplit(clean_lines[1], "\\s+")[[1]])
  n <- header[1]
  m <- header[2]
  
  # Initialize matrices (1-indexed for R)
  # machine[j, k] = machine assigned to k-th operation of job j
  # duration[j, k] = processing time of k-th operation of job j
  machine <- matrix(0L, nrow = n, ncol = m)
  duration <- matrix(0L, nrow = n, ncol = m)
  
  for (j in 1:n) {
    vals <- as.integer(strsplit(clean_lines[j + 1], "\\s+")[[1]])
    # Odd indices are 0-indexed machine IDs (+1 for R); even indices are durations
    machine[j, ] <- vals[seq(1, 2 * m, by = 2)] + 1L # machine index starts from 1
    duration[j, ] <- vals[seq(2, 2 * m, by = 2)]
  }
  
  list(n = n, m = m, machine = machine, duration = duration)
}


# 2. Load Real Dataset: ft06 (Fisher & Thompson 1963) from JSPLIB

# 2.1 Load from inline text
ft06_raw <- c(
  "#+++++++++++++++++++++++++++++",
  "# instance ft06",
  "#+++++++++++++++++++++++++++++",
  "# Fisher and Thompson 6x6 instance, alternate name (mt06)",
  "6 6",
  "2 1  0 3  1 6  3 7  5 3  4 6",
  "1 8  2 5  4 10 5 10 0 10 3 4",
  "2 5  3 4  5 8  0 9  1 1  4 7",
  "1 5  0 5  2 5  3 3  4 8  5 9",
  "2 9  1 3  4 5  5 4  0 3  3 1",
  "1 3  3 3  5 9  0 10 4 4  2 1"
)

inst <- parse_jsplib(ft06_raw)

# 2.2 Load saved instance
ft10_raw <- readLines("instances/ft10.txt")

inst <- parse_jsplib(ft10_raw)
n <- inst$n
m <- inst$m
mach <- inst$machine
proc <- inst$duration

# Big-M upper bound (sum of all processing times)
M <- sum(proc)

# Precompute pairs of operations (j1, k1) and (j2, k2) that share the same machine
ops_df <- expand.grid(j = 1:n, k = 1:m)
ops_df$machine <- mapply(function(j, k) mach[j, k], ops_df$j, ops_df$k)

shared_pairs <- inner_join(ops_df, ops_df, by = "machine", suffix = c("1", "2"),
                           relationship = "many-to-many") %>%
  filter(j1 < j2)

# 3. Build Disjunctive MILP Model
model <- MIPModel() %>%
  # Start time S[j, k] of the k-th operation of job j
  add_variable(S[j, k], j = 1:n, k = 1:m, type = "continuous", lb = 0) %>%
  
  # Binary precedence variable y[j1, k1, j2, k2] = 1 if (j1, k1) precedes (j2, k2) on shared machine
  add_variable(y[j1, k1, j2, k2], j1 = 1:n, k1 = 1:m, j2 = 1:n, k2 = 1:m, type = "binary") %>%
  
  # Makespan variable C_max
  add_variable(C_max, type = "continuous", lb = 0) %>%
  
  # Objective: Minimize makespan
  set_objective(C_max, "min") %>%
  
  # Constraint 1: Job technological precedence (operation k+1 starts after k finishes)
  add_constraint(S[j, k + 1] >= S[j, k] + proc[j, k], j = 1:n, k = 1:(m - 1)) %>%
  
  # Constraint 2: Makespan definition (must be >= completion time of last operation of every job)
  add_constraint(C_max >= S[j, m] + proc[j, m], j = 1:n)

# Constraint 3: Machine disjunctive constraints (no overlap on the same machine)
for (row in seq_len(nrow(shared_pairs))) {
  j1 <- shared_pairs$j1[row]
  k1 <- shared_pairs$k1[row]
  j2 <- shared_pairs$j2[row]
  k2 <- shared_pairs$k2[row]
  
  model <- model %>%
    add_constraint(S[j2, k2] >= S[j1, k1] + proc[j1, k1] - M * (1 - y[j1, k1, j2, k2])) %>%
    add_constraint(S[j1, k1] >= S[j2, k2] + proc[j2, k2] - M * y[j1, k1, j2, k2])
}

# 4. Solve with GLPK
#result <- solve_model(model, with_ROI(solver = "glpk"))

# 4. Solve with HiGHS (with time limit, MIP gap tolerance, and solver logs)
result <- solve_model(
  model,
  with_ROI(
    solver = "highs",
    time_limit = 16000,        # Stop after 60 seconds
    mip_rel_gap = 0.01,     # 1% relative optimality gap tolerance (set 0 for exact)
    #simplex_iteration_limit = 5000, # Max simplex LP iterations
    #ipm_iteration_limit = 5000,     # Max interior-point LP iterations (if used)
    objective_target = 949,
    log_to_console = TRUE   # Display HiGHS branch-and-bound progress
    #see highs::highs_available_solver_options()
  )
)

cat("Solver Status:", solver_status(result), "\n")
cat("Optimal Makespan (C_max):", objective_value(result), "\n\n")
# Optima: https://github.com/tamy0612/JSPLIB/blob/master/instances.json

# 5. Extract and Display Optimal Schedule
schedule <- get_solution(result, S[j, k]) %>%
  mutate(
    machine = mapply(function(jj, kk) mach[jj, kk], j, k),
    duration = mapply(function(jj, kk) proc[jj, kk], j, k),
    end = value + duration
  ) %>%
  rename(job = j, op_order = k, start = value) %>%
  arrange(job, op_order)

print(schedule)
# Export as a tab-delimited text file
write.table(schedule, file = paste("schedules/ft10.",trimws(objective_value(result)),".txt", sep=""), sep = "\t", row.names = FALSE, quote = FALSE)

# 6. Gantt Chart
# 6.1. Extract solution and compute operation intervals
c_max <- objective_value(result)

schedule_df <- get_solution(result, S[j, k]) %>%
  mutate(
    machine = mapply(function(jj, kk) mach[jj, kk], j, k),
    duration = mapply(function(jj, kk) proc[jj, kk], j, k),
    end = value + duration,
    job_label = factor(paste0("J", j), levels = paste0("J", 1:n)),
    machine_label = factor(paste0("Machine ", machine), levels = paste0("Machine ", m:1)),
    op_text = paste0("J", j, ".", k) # e.g., J1.2 = Job 1, Operation 2
  ) %>%
  rename(job = j, op_order = k, start = value)

# 6.2. Plot Machine-Centric Gantt Chart
gantt_plot <- ggplot(schedule_df) +
  # Draw operation blocks
  geom_rect(
    aes(
      xmin = start,
      xmax = end,
      ymin = as.numeric(machine_label) - 0.38,
      ymax = as.numeric(machine_label) + 0.38,
      fill = job_label
    ),
    color = "white",
    linewidth = 0.4
  ) +
  # Add operation labels inside blocks (automatically hide on tiny blocks if needed)
  geom_text(
    aes(
      x = (start + end) / 2,
      y = as.numeric(machine_label),
      label = ifelse(duration >= c_max * 0.03, op_text, "")
    ),
    color = "white",
    fontface = "bold",
    size = 3
  ) +
  # Vertical dashed line indicating the makespan (C_max)
  geom_vline(
    xintercept = c_max,
    linetype = "dashed",
    color = "#D90429",
    linewidth = 0.8
  ) +
  annotate(
    "text",
    x = c_max,
    y = m + 0.55,
    label = paste0("Makespan = ", round(c_max, 1)),
    color = "#D90429",
    fontface = "bold",
    hjust = 1.05,
    size = 3.5
  ) +
  # Format axes and theme
  scale_y_continuous(
    breaks = 1:m,
    labels = levels(schedule_df$machine_label),
    expand = expansion(add = c(0.5, 0.8))
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0.01, 0.05))
  ) +
  scale_fill_viridis_d(option = "turbo", name = "Job") +
  labs(
    title = sprintf("JSSP Optimal / Best Schedule (%d Jobs x %d Machines)", n, m),
    subtitle = sprintf("Solver: HiGHS | Makespan (C_max): %g | Labels show Job.Operation", round(c_max, 1)),
    x = "Time",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )

print(gantt_plot)

