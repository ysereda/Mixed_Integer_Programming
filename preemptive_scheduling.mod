# ==============================================================================
# Single-Machine Preemptive Scheduling with Overtime & Lateness (MILP)
# ==============================================================================

param n integer >= 1;                 # Number of jobs
param T integer >= 1;                 # Planning horizon (number of periods)

set I := 1..n;                        # Set of jobs
set PERIODS := 1..T;                  # Set of time periods

# Input Parameters
param r {I} integer >= 1, <= T;       # Release period of job i
param d {I} integer >= 1, <= T;       # Due period of job i
param alpha_R > 0;                    # Max fraction of a job per regular shift
param alpha_O >= 0;                   # Max fraction of a job per overtime shift
param w_L > 0;                        # Penalty weight per late job
param c_o > 0;                        # Overtime cost per unit of job work

# Decision Variables
var x {i in I, t in PERIODS} >= 0, <= min(1, alpha_R);  # Regular time fraction
var v {i in I, t in PERIODS} >= 0, <= min(1, alpha_O);  # Overtime fraction
var y {i in I, t in PERIODS} binary;                    # 1 if job i finishes in period t
var f {i in I} integer >= r[i], <= T;                   # Completion period of job i
var l {i in I} integer >= 0;                            # Tardiness (late periods)
var L {i in I} binary;                                  # Lateness indicator (1 if late)

# Fix variables before each job's release period to 0
subject to Pre_Release_X {i in I, t in PERIODS: t < r[i]}:
    x[i,t] = 0;

subject to Pre_Release_V {i in I, t in PERIODS: t < r[i]}:
    v[i,t] = 0;

subject to Pre_Release_Y {i in I, t in PERIODS: t < r[i]}:
    y[i,t] = 0;

# Objective Function: Minimize weighted number of late jobs + overtime cost
minimize Total_Cost:
    w_L * sum {i in I} L[i] + c_o * sum {t in PERIODS, i in I} v[i,t];

# 1. Each job finishes in exactly one period on or after its release period
subject to Single_Finish_Period {i in I}:
    sum {t in r[i]..T} y[i,t] = 1;

# 2. Finishing time definition
subject to Finishing_Time {i in I}:
    f[i] = sum {t in r[i]..T} t * y[i,t];

# 3. Tardiness definition: l[i] >= max(0, f[i] - d[i])
subject to Tardiness_Def {i in I}:
    l[i] >= f[i] - d[i];

# 4. Regular time capacity limit per period
subject to Regular_Capacity {t in PERIODS}:
    sum {i in I} x[i,t] <= alpha_R;

# 5. Overtime capacity limit per period
subject to Overtime_Capacity {t in PERIODS}:
    sum {i in I} v[i,t] <= alpha_O;

# 6. Full completion of each job across the horizon
subject to Job_Completion {i in I}:
    sum {t in r[i]..T} (x[i,t] + v[i,t]) = 1;

# 7. Cumulative work must reach 1 by the chosen completion period gamma
subject to Completion_Precedence {i in I, gamma in r[i]..T}:
    sum {t in r[i]..gamma} (x[i,t] + v[i,t]) >= y[i,gamma];

# 8. Linearization of binary lateness indicator L[i]
subject to Lateness_Upper {i in I}:
    l[i] <= T * L[i];

subject to Lateness_Lower {i in I}:
    l[i] >= L[i];