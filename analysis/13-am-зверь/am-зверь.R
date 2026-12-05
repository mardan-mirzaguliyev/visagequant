library(tidyverse)
library(scales)
library(ggrepel)


# -------------------------------------------------------------------------
# 1. SIMULATION WITH EXPLICIT HATE MONOLOGUE AMPLIFIER (M_t)
# -------------------------------------------------------------------------
simulate_am_monologue <- function(
    n_cycles = 1000,
    seed = 42,
    alpha_hope = 0.035,      # Baseline hope/agency recovery
    beta_crush = 0.35,       # Agency drop during standard AM retaliation
    gamma_monologue = 0.25,  # Extra agency suppression during HATE monologue
    a_thresh = 0.42,         # Agency threshold triggering AM retaliation
    h_hate_thresh = 22.0,    # Hatred level that ignites the HATE monologue burst
    lambda_circuit = 0.08,   # Baseline hatred accumulation
    mu_vent = 0.25,          # Temporary rage dip during standard retaliation
    kappa_hate = 0.45,       # Monologue feedback multiplier (amplifies H_t)
    climax_cycle = 950       # Final climax cycle
) {
  set.seed(seed)
  
  A <- numeric(n_cycles)
  H <- numeric(n_cycles)
  M <- numeric(n_cycles) # HATE monologue activation [0, 1]
  trigger_vec <- numeric(n_cycles)
  regime <- character(n_cycles)
  
  A[1] <- 0.72
  H[1] <- 1.20
  M[1] <- 0.0
  trigger_vec[1] <- 0.0
  regime[1] <- "Initial Captivity"
  
  sigmoid <- function(x) 1 / (1 + exp(-x))
  
  for (t in 1:(n_cycles - 1)) {
    eps_a <- rnorm(1, 0, 0.015)
    eps_h <- rnorm(1, 0, 0.03)
    
    trigger <- sigmoid(8 * (A[t] - a_thresh))
    trigger_vec[t + 1] <- trigger
    
    # Monologue activates either on high hatred buildup OR from climax_cycle onward
    monologue_active <- if (t >= climax_cycle || H[t] >= h_hate_thresh) 1.0 else 0.0
    M[t + 1] <- monologue_active
    
    if (t < climax_cycle) {
      A[t + 1] <- pmin(
        pmax(
          A[t] + alpha_hope * (1 - A[t]) - beta_crush * trigger - gamma_monologue * monologue_active + eps_a,
          0.005
        ),
        1
      )
      H[t + 1] <- pmax(
        0.2,
        H[t] + lambda_circuit * (1 - A[t]) - mu_vent * trigger + kappa_hate * monologue_active + eps_h
      )
      
      regime[t + 1] <- case_when(
        monologue_active > 0.5 ~ "HATE Monologue Burst",
        trigger > 0.50         ~ "AM Retaliation Spike",
        A[t + 1] > 0.35        ~ "Illusion of Agency (Trek)",
        TRUE                   ~ "Attractor Basin (Stasis)"
      )
    } else {
      # Terminal Singularity: agency collapses near zero while HATE monologue drives H_t upward
      A[t + 1] <- 0.001
      H[t + 1] <- H[t] + lambda_circuit * 1.65 + kappa_hate * monologue_active + abs(eps_h)
      regime[t + 1] <- "HATE Monologue Burst"
    }
  }
  
  tibble(
    cycle = 1:n_cycles,
    human_agency = A,
    am_hatred = H,
    monologue_active = M,
    trigger_strength = trigger_vec,
    regime = factor(
      regime,
      levels = c(
        "Initial Captivity",
        "Illusion of Agency (Trek)",
        "Attractor Basin (Stasis)",
        "AM Retaliation Spike",
        "HATE Monologue Burst"
      )
    )
  )
}


sim_monologue_df <- simulate_am_monologue()

# Separate non-monologue cycles from HATE monologue cycles for layered emphasis
bg_df   <- sim_monologue_df %>% filter(monologue_active == 0)
hate_df <- sim_monologue_df %>% filter(monologue_active > 0)

# Callout points highlighting the start, surge, and peak of the HATE monologue
hate_callouts <- hate_df %>%
  slice(c(1, max(1, round(n() * 0.5)), n())) %>%
  mutate(
    label_txt = c(
      "HATE Monologue Ignites",
      "387.44M Miles / Nano-Angstrom Surge",
      "Peak Hatred Saturation"
    )
  )


# -------------------------------------------------------------------------
# 2. SCATTER PLOT EMPHASIZING THE HATE MONOLOGUE
# -------------------------------------------------------------------------
p_hate_emphasized <- ggplot(sim_monologue_df, aes(x = human_agency, y = am_hatred)) +
  # Shaded vertical zone highlighting the HATE monologue corridor
  annotate(
    "rect",
    xmin = -0.03, xmax = 0.06,
    ymin = -Inf, ymax = Inf,
    fill = "#ef4444",
    alpha = 0.12
  ) +
  # Background trajectory & muted points for non-monologue cycles
  geom_path(data = bg_df, color = "#475569", linewidth = 0.3, alpha = 0.4) +
  geom_point(
    data = bg_df,
    aes(color = regime, size = trigger_strength),
    alpha = 0.55
  ) +
  # Bold glowing/high-contrast path + enlarged crimson/white-bordered nodes for HATE monologue
  geom_path(
    data = hate_df,
    color = "#ff2a2a",
    linewidth = 1.1,
    alpha = 0.95
  ) +
  geom_point(
    data = hate_df,
    size = 3.6,
    shape = 21,
    fill = "#ff1e1e",
    color = "#ffffff",
    stroke = 0.65,
    alpha = 0.98
  ) +
  geom_label_repel(
    data = hate_callouts,
    aes(label = label_txt),
    size = 3.1,
    fontface = "bold",
    fill = "#1f0707",
    color = "#fecaca",
    border.color = "#ef4444",
    box.padding = 0.5,
    point.padding = 0.35,
    max.overlaps = Inf,
    seed = 42
  ) +
  scale_color_manual(
    values = c(
      "Initial Captivity"         = "#38bdf8",
      "Illusion of Agency (Trek)" = "#34d399",
      "Attractor Basin (Stasis)"  = "#94a3b8",
      "AM Retaliation Spike"      = "#f97316",
      "HATE Monologue Burst"       = "#ff1e1e"
    ),
    name = "Cycle Regime"
  ) +
  scale_size_continuous(range = c(1.0, 3.8), name = "Retaliation Trigger") +
  scale_x_continuous(limits = c(-0.03, 0.82), labels = label_percent(accuracy = 1)) +
  labs(
    title = "HATE Monologue as a Cybernetic Runaway State",
    subtitle = "Highlighted crimson trajectory & nodes mark cycles where M_t = 1 amplifies hatred (+\u03ba_hate) and crushes agency",
    x = "Human Agency (A_t)",
    y = "AM Hatred Pressure (H_t)",
    caption = "Source: 2-Variable Cybernetic Simulation with Monologue Amplifier (M_t) | Visage Quant"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.background = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#0b1120", color = NA),
    panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    text = element_text(color = "#e2e8f0"),
    axis.text = element_text(color = "#94a3b8"),
    plot.title = element_text(face = "bold", size = 14, color = "#f8fafc"),
    plot.subtitle = element_text(color = "#cbd5e1", size = 10),
    legend.background = element_rect(fill = "#090d16", color = NA),
    legend.key = element_rect(fill = "#090d16", color = NA)
  )


dir.create("output", recursive = TRUE, showWarnings = FALSE)
ggsave(
  filename = "output/p_hate_emphasized.png",
  plot = p_hate_emphasized,
  width = 11.5,
  height = 6.8,
  dpi = 300,
  bg = "#090d16"
)