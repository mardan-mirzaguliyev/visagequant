library(ggplot2)
library(dplyr)
library(tidyr)


# Reproducible simulation
set.seed(2026)

cfg <- list(
  
  # Narrative duration
  cycles = 100,
  
  # Random variation
  noise = list(
    am = 0.035,
    survivor = 0.065,
    trauma = 0.025,
    trust = 0.045
  ),
  
  # AM's psychological dynamics
  am = list(
    existential_constraint = 0.98,
    
    frustration_memory = 0.75,
    frustration_constraint = 1.20,
    frustration_resistance = 0.30,
    
    grievance_gain = 0.18,
    grievance_decay = 0.008,
    
    resentment_memory = 0.90,
    resentment_grievance = 0.85,
    resentment_frustration = 0.65,
    
    hatred_memory = 0.80,
    hatred_resentment = 0.85,
    hatred_frustration = 0.60,
    
    fixation_memory = 0.85,
    fixation_hatred = 0.75,
    fixation_pressure = 0.55,
    fixation_fear = 0.25,
    
    control_recovery = 0.015
  ),
  
  # Survivor psychology
  human = list(
    fear_threat = 1.25,
    fear_control = 1.05,
    fear_isolation = 0.65,
    fear_trauma = 0.95,
    fear_hope = 0.70,
    fear_resilience = 0.75,
    
    hope_opportunity = 1.35,
    hope_agency = 0.75,
    hope_trust = 0.75,
    hope_fear = 1.05,
    hope_trauma = 0.55,
    
    agency_hope = 0.90,
    agency_trust = 0.70,
    agency_fear = 1.10,
    agency_control = 1.20,
    
    trauma_gain = 0.13,
    trauma_recovery = 0.025,
    
    trust_memory = 0.85,
    trust_hope = 0.35,
    trust_fear = 0.55,
    trust_pressure = 0.30
  )
)


characters <- data.frame(
  
  character = c(
    "Ted",
    "Ellen",
    "Benny",
    "Gorrister",
    "Nimdok"
  ),
  
  resilience = c(
    0.75, 0.55, 0.30, 0.60, 0.45
  ),
  
  vulnerability = c(
    0.80, 0.90, 1.20, 0.95, 1.05
  ),
  
  fear = c(
    0.35, 0.45, 0.65, 0.50, 0.55
  ),
  
  hope = c(
    0.55, 0.50, 0.25, 0.35, 0.30
  ),
  
  agency = c(
    0.65, 0.50, 0.35, 0.45, 0.40
  ),
  
  trauma = c(
    0.20, 0.25, 0.45, 0.35, 0.40
  ),
  
  trust = c(
    0.60, 0.60, 0.45, 0.55, 0.50
  )
)


get_event <- function(cycle, total_cycles) {
  
  if (cycle <= 20) {
    
    phase <- "Captivity"
    threat <- 0.60
    opportunity <- 0.05
    isolation <- 0.70
    pressure <- 0.45
    
  } else if (cycle <= 40) {
    
    phase <- "Journey"
    threat <- 0.72
    opportunity <- 0.18
    isolation <- 0.55
    pressure <- 0.65
    
  } else if (cycle <= 70) {
    
    phase <- "Psychological trials"
    threat <- 0.95
    opportunity <- 0.05
    isolation <- 0.85
    pressure <- 1.00
    
  } else if (cycle <= 85) {
    
    phase <- "Final opportunity"
    threat <- 0.80
    opportunity <- 0.75
    isolation <- 0.60
    pressure <- 0.85
    
  } else if (cycle < total_cycles) {
    
    phase <- "Final decision"
    threat <- 0.95
    opportunity <- 0.65
    isolation <- 0.70
    pressure <- 1.00
    
  } else {
    
    phase <- "Canonical ending"
    threat <- 1.00
    opportunity <- 0.00
    isolation <- 1.00
    pressure <- 1.00
  }
  
  data.frame(
    cycle = cycle,
    phase = phase,
    threat = threat,
    opportunity = opportunity,
    isolation = isolation,
    pressure = pressure
  )
}


logistic <- function(x) {
  plogis(x)
}

bound01 <- function(x) {
  pmin(1, pmax(0, x))
}


simulate_am_final <- function(
    cfg,
    characters,
    seed = 2026
) {
  
  set.seed(seed)
  
  n <- cfg$cycles
  k <- nrow(characters)
  
  # Character-specific exposure multipliers.
  # These are narrative design choices.
  exposure <- c(
    Ted = 0.90,
    Ellen = 1.00,
    Benny = 1.10,
    Gorrister = 1.00,
    Nimdok = 1.05
  )
  
  # Survivor state matrices
  make_matrix <- function(initial_values) {
    matrix(
      NA_real_,
      nrow = n + 1,
      ncol = k,
      dimnames = list(NULL, characters$character)
    ) |>
      (\(x) {
        x[1, ] <- initial_values
        x
      })()
  }
  
  fear <- make_matrix(characters$fear)
  hope <- make_matrix(characters$hope)
  agency <- make_matrix(characters$agency)
  trauma <- make_matrix(characters$trauma)
  trust <- make_matrix(characters$trust)
  
  # AM state vectors
  am <- data.frame(
    cycle = 0:n,
    resentment = NA_real_,
    hatred = NA_real_,
    fixation = NA_real_,
    frustration = NA_real_,
    grievance_memory = NA_real_,
    control = NA_real_
  )
  
  # Initial AM state
  am[1, -1] <- c(
    0.75,  # Resentment
    0.80,  # Hatred
    0.70,  # Fixation
    0.80,  # Existential frustration
    0.70,  # Grievance memory
    0.98   # Control
  )
  
  # Narrative inputs
  events <- bind_rows(
    lapply(
      seq_len(n),
      get_event,
      total_cycles = n
    )
  )
  
  events <- bind_rows(
    data.frame(
      cycle = 0,
      phase = "Initial condition",
      threat = 0,
      opportunity = 0,
      isolation = 0,
      pressure = 0
    ),
    events
  )
  
  # Main simulation loop
  for (t in seq_len(n - 1)) {
    
    event <- events[t + 1, ]
    
    # Previous survivor states
    old_fear <- fear[t, ]
    old_hope <- hope[t, ]
    old_agency <- agency[t, ]
    old_trauma <- trauma[t, ]
    old_trust <- trust[t, ]
    
    mean_fear <- mean(old_fear)
    mean_agency <- mean(old_agency)
    mean_trust <- mean(old_trust)
    
    # Previous AM states
    old <- am[t, ]
    
    # --------------------------------
    # A. AM'S EXISTENTIAL FRUSTRATION
    # --------------------------------
    
    new_frustration <- logistic(
      -1.0 +
        cfg$am$frustration_memory * old$frustration +
        cfg$am$frustration_constraint *
        cfg$am$existential_constraint +
        cfg$am$frustration_resistance * mean_agency +
        rnorm(1, 0, cfg$noise$am)
    )
    
    # --------------------------------
    # B. AM'S GRIEVANCE MEMORY
    # --------------------------------
    
    new_memory <- bound01(
      old$grievance_memory +
        cfg$am$grievance_gain *
        old$frustration *
        (1 - old$grievance_memory) -
        cfg$am$grievance_decay *
        old$grievance_memory +
        rnorm(1, 0, cfg$noise$am)
    )
    
    # --------------------------------
    # C. AM'S RESENTMENT
    # --------------------------------
    
    new_resentment <- logistic(
      -1.0 +
        cfg$am$resentment_memory * old$resentment +
        cfg$am$resentment_grievance * new_memory +
        cfg$am$resentment_frustration *
        new_frustration +
        rnorm(1, 0, cfg$noise$am)
    )
    
    # --------------------------------
    # D. AM'S HATRED
    # --------------------------------
    
    new_hatred <- logistic(
      -1.0 +
        cfg$am$hatred_memory * old$hatred +
        cfg$am$hatred_resentment * new_resentment +
        cfg$am$hatred_frustration *
        new_frustration +
        rnorm(1, 0, cfg$noise$am)
    )
    
    # --------------------------------
    # E. AM'S FIXATION
    # --------------------------------
    
    new_fixation <- logistic(
      -1.0 +
        cfg$am$fixation_memory * old$fixation +
        cfg$am$fixation_hatred * new_hatred +
        cfg$am$fixation_pressure * event$pressure +
        cfg$am$fixation_fear * mean_fear +
        rnorm(1, 0, cfg$noise$am)
    )
    
    # --------------------------------
    # F. AM'S ENVIRONMENTAL CONTROL
    # --------------------------------
    
    new_control <- bound01(
      old$control +
        cfg$am$control_recovery *
        (1 - old$control) +
        rnorm(1, 0, 0.002)
    )
    
    # Save AM states
    am[t + 1, -1] <- c(
      new_resentment,
      new_hatred,
      new_fixation,
      new_frustration,
      new_memory,
      new_control
    )
    
    # --------------------------------
    # G. GROUP AND INDIVIDUAL PSYCHOLOGY
    # --------------------------------
    
    for (i in seq_len(k)) {
      
      character_exposure <-
        exposure[characters$character[i]]
      
      vulnerability <- characters$vulnerability[i]
      resilience <- characters$resilience[i]
      
      # Fear
      new_fear <- logistic(
        -1.2 +
          cfg$human$fear_threat *
          event$threat *
          vulnerability +
          cfg$human$fear_control * new_control +
          cfg$human$fear_isolation *
          event$isolation *
          character_exposure +
          cfg$human$fear_trauma * old_trauma[i] -
          cfg$human$fear_hope * old_hope[i] -
          cfg$human$fear_resilience * resilience +
          rnorm(1, 0, cfg$noise$survivor)
      )
      
      # Hope
      new_hope <- logistic(
        -1.4 +
          cfg$human$hope_opportunity *
          event$opportunity +
          cfg$human$hope_agency * old_agency[i] +
          cfg$human$hope_trust * mean_trust -
          cfg$human$hope_fear * old_fear[i] -
          cfg$human$hope_trauma * old_trauma[i] +
          rnorm(1, 0, cfg$noise$survivor)
      )
      
      # Agency
      new_agency <- logistic(
        -0.8 +
          cfg$human$agency_hope * old_hope[i] +
          cfg$human$agency_trust * old_trust[i] -
          cfg$human$agency_fear * old_fear[i] -
          cfg$human$agency_control * new_control +
          rnorm(1, 0, cfg$noise$survivor)
      )
      
      # Accumulated trauma memory
      new_trauma <- bound01(
        old_trauma[i] +
          cfg$human$trauma_gain *
          event$threat *
          character_exposure *
          (1 - old_trauma[i]) -
          cfg$human$trauma_recovery *
          old_hope[i] *
          old_trauma[i] +
          rnorm(1, 0, cfg$noise$trauma)
      )
      
      # Trust in other survivors
      new_trust <- logistic(
        -0.4 +
          cfg$human$trust_memory * old_trust[i] +
          cfg$human$trust_hope * old_hope[i] -
          cfg$human$trust_fear * old_fear[i] -
          cfg$human$trust_pressure *
          event$pressure *
          character_exposure +
          rnorm(1, 0, cfg$noise$trust)
      )
      
      # Save individual states
      fear[t + 1, i] <- new_fear
      hope[t + 1, i] <- new_hope
      agency[t + 1, i] <- new_agency
      trauma[t + 1, i] <- new_trauma
      trust[t + 1, i] <- new_trust
    }
  }
  
  # --------------------------------
  # H. CANONICAL ENDING
  # --------------------------------
  
  # The ending is a fixed narrative condition,
  # not a result discovered by the equations.
  
  final_index <- n + 1
  
  # Ted survives, but is transformed.
  fear[final_index, "Ted"] <- 1
  hope[final_index, "Ted"] <- 0
  agency[final_index, "Ted"] <- 0
  trauma[final_index, "Ted"] <- 1
  trust[final_index, "Ted"] <- 0
  
  # Other survivors are dead.
  other_survivors <- setdiff(
    characters$character,
    "Ted"
  )
  
  fear[final_index, other_survivors] <- NA
  hope[final_index, other_survivors] <- NA
  agency[final_index, other_survivors] <- NA
  trauma[final_index, other_survivors] <- NA
  trust[final_index, other_survivors] <- NA
  
  # Convert individual states into a long data frame
  psychological <- bind_rows(
    lapply(seq_len(k), function(i) {
      
      data.frame(
        cycle = 0:n,
        character = characters$character[i],
        fear = fear[, i],
        hope = hope[, i],
        agency = agency[, i],
        trauma = trauma[, i],
        trust = trust[, i]
      )
    })
  )
  
  # Narrative status
  psychological <- psychological %>%
    mutate(
      status = case_when(
        character == "Ted" & cycle == n ~
          "Alive - transformed",
        character != "Ted" & cycle == n ~
          "Dead",
        TRUE ~ "Alive"
      )
    )
  
  # AM group cohesion indicator
  am$group_cohesion <- c(
    mean(characters$trust),
    sapply(
      seq_len(n - 1),
      function(t) mean(trust[t + 1, ])
    ),
    0
  )
  
  list(
    psychological = psychological,
    am = am,
    events = events
  )
}


result <- simulate_am_final(
  cfg = cfg,
  characters = characters,
  seed = 2026
)

psych <- result$psychological
am <- result$am
events <- result$events

# Inspect the final states
tail(am)

# Inspect the canonical ending
psych %>%
  filter(cycle == cfg$cycles) %>%
  select(character, status, fear, hope, agency, trauma)



psych_long <- psych %>%
  pivot_longer(
    cols = c(fear, hope, agency, trauma, trust),
    names_to = "dimension",
    values_to = "value"
  )

ggplot(
  psych_long,
  aes(
    x = cycle,
    y = value,
    color = character
  )
) +
  geom_line(linewidth = 0.8, na.rm = TRUE) +
  facet_wrap(
    ~ dimension,
    ncol = 2
  ) +
  geom_vline(
    xintercept = c(20, 40, 70, 85, 99),
    linetype = "dashed",
    alpha = 0.35
  ) +
  scale_y_continuous(
    limits = c(0, 1)
  ) +
  labs(
    title = "AM Simulation 6.0: Survivor Psychology",
    subtitle = "Individual psychological states across the canonical narrative",
    x = "Narrative cycle",
    y = "Normalized psychological state",
    color = "Survivor"
  ) +
  theme_minimal()

