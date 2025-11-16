library(ggplot2)
library(gganimate)
library(dplyr)
library(tidyr)
library(ggforce)
library(av)

# -------------------------
# PARAMETERS
# -------------------------
initial_infected <- 1
n <- 100  
nsteps <- 300
infection_radius <- 0.05
infection_prob <- 0.25
recovery_time <- 30
speed <- 0.01

# NEW CENTRAL LOCATION PARAMETERS
use_central_location <- FALSE  # Toggle central location on/off
central_location_x <- c(0.4, 0.6)  # x boundaries of central location
central_location_y <- c(0.4, 0.6)  # y boundaries of central location
visit_probability <- 0.02  # Probability per timestep of deciding to visit central location
visit_duration <- 15  # How long agents stay at/near central location

# QUARANTINE PROTOCOL PARAMETERS
use_quarantine <- FALSE  # Toggle quarantine on/off
quarantine_x <- c(0.75, 0.95)  # x boundaries of quarantine zone
quarantine_y <- c(0.05, 0.25)  # y boundaries of quarantine zone
detection_delay <- 20  # Time steps after infection before quarantine
quarantine_effectiveness <- 0.9  # Probability infected agent goes to quarantine (0.9 = 90%)
quarantine_leakiness <- 0.01  # Probability per timestep of escaping quarantine (0.01 = 1%)

# ASYMPTOMATIC CARRIERS PARAMETERS
use_asymptomatic <- FALSE  # Toggle asymptomatic carriers on/off
asymptomatic_rate <- 0.3  # Proportion of infections that are asymptomatic (0.3 = 30%)
asymptomatic_infectiousness <- 0.5  # Relative infectiousness of asymptomatic vs symptomatic (0.5 = 50%)

# SUPERSPREADER EVENTS PARAMETERS
use_superspreader <- FALSE  # Toggle superspreader events on/off
superspreader_frequency <- 0.02  # Probability per timestep of an event occurring (0.02 = 2%)
superspreader_duration <- 20  # How long the event lasts (timesteps)
superspreader_x <- c(0.35, 0.65)  # x boundaries of superspreader event location
superspreader_y <- c(0.35, 0.65)  # y boundaries of superspreader event location
superspreader_attraction <- 0.15  # Probability per timestep that an agent joins the event

# MORTALITY PARAMETERS
use_mortality <- FALSE  # Toggle mortality/death feature on/off
mortality_rate <- 0.15  # Proportion of infected who die vs recover (0.15 = 15% die, 85% recover)

# REINFECTION PARAMETERS
use_reinfection <- FALSE  # Toggle reinfection on/off
reinfection_delay <- 30  # Time steps after recovery before susceptible to reinfection
reinfection_susceptibility <- 0.5  # Relative susceptibility of recovered vs never-infected (0.5 = 50%)

# SOCIAL DISTANCING PARAMETERS
use_social_distancing <- FALSE  # Toggle social distancing on/off
social_distancing_start <- 50  # Time step when social distancing begins
social_distancing_compliance <- 0.7  # Proportion of population that complies (0.7 = 70%)
# No end time - intervention continues once started
avg_household_size <- 2  # Average household size
household_size_range <- c(1, 5)  # Range of household sizes (1-5 people)
household_radius <- 0.04  # How close household members stay together
household_visual_size <- 0.06  # Size of household square for visualization
essential_trip_probability <- 0.005  # Probability per timestep of making an essential trip (0.5%)
essential_trip_duration <- 15  # How long an essential trip lasts (timesteps)

# HOSPITAL CAPACITY PARAMETERS
use_hospital_capacity <- FALSE  # Toggle hospital capacity limits on/off
hospital_beds <- 10  # Number of available ICU beds (for population of 100, this is 10%)
hospitalization_rate <- 0.20  # Proportion of infected that need hospitalization (20%)
base_mortality_rate <- 0.15  # Mortality rate when hospital has capacity
overflow_mortality_rate <- 0.50  # Mortality rate when hospital is overwhelmed (much higher)
hospital_x <- c(0.05, 0.25)  # x boundaries of hospital zone
hospital_y <- c(0.75, 0.95)  # y boundaries of hospital zone

# MORTALITY PARAMETERS
use_mortality <- FALSE  # Toggle mortality (death vs recovery) on/off
mortality_rate <- 0.15  # Proportion of infected that die (0.15 = 15%)
symptomatic_mortality_rate <- 0.20  # Mortality rate for symptomatic (20%)
asymptomatic_mortality_rate <- 0.02  # Mortality rate for asymptomatic (2%)

set.seed(123)

# -------------------------
# INITIAL POPULATION
# -------------------------
pop <- data.frame(
  id = 1:n,
  x = runif(n),
  y = runif(n),
  dx = runif(n, -speed, speed),
  dy = runif(n, -speed, speed),
  status = "S",
  infected_time = NA,
  infected_by = NA,
  infections_caused = 0,
  visiting_central = FALSE,  # Is agent currently visiting central location
  visit_timer = 0,  # Countdown timer for visit duration
  in_quarantine = FALSE,  # Is agent currently in quarantine
  quarantine_eligible = FALSE,  # Has agent been detected and should be quarantined
  is_asymptomatic = FALSE,  # Is this infection asymptomatic
  at_superspreader = FALSE,  # Is agent at superspreader event
  superspreader_timer = 0,  # Countdown timer for superspreader event participation
  recovery_time_stamp = NA,  # Time step when agent recovered (for reinfection)
  times_infected = 0,  # Count of how many times infected (for tracking reinfections)
  social_distancing = FALSE,  # Does this agent practice social distancing
  household_id = NA,  # Which household does this agent belong to
  household_x = NA,  # Home x position
  household_y = NA,  # Home y position
  on_essential_trip = FALSE,  # Currently on essential trip
  essential_trip_timer = 0,  # Countdown for essential trip
  needs_hospitalization = FALSE,  # Does this infected agent need ICU
  in_hospital = FALSE,  # Currently in hospital
  hospital_admission_time = NA  # When agent was admitted to hospital
)
pop$status[sample(1:n, initial_infected)] <- "I"
pop$infected_time[pop$status == "I"] <- 0

# Randomly assign social distancing compliance and create households
if (use_social_distancing) {
  compliant_agents <- sample(1:n, round(n * social_distancing_compliance))
  pop$social_distancing[compliant_agents] <- TRUE
  
  # Assign households to compliant agents using realistic distribution
  # Use geometric-like distribution to get average of 2
  household_counter <- 1
  household_info <- data.frame(household_id = integer(), 
                               home_x = numeric(), 
                               home_y = numeric(), 
                               size = integer())
  
  i <- 1
  while (i <= length(compliant_agents)) {
    # Generate household size with average ~2
    # Use weighted sampling: 1 person (20%), 2 people (40%), 3 people (20%), 4 people (15%), 5 people (5%)
    household_size <- sample(household_size_range[1]:household_size_range[2], 
                             1, 
                             prob = c(0.20, 0.40, 0.20, 0.15, 0.05))
    household_members <- compliant_agents[i:min(i + household_size - 1, length(compliant_agents))]
    
    # Assign random household location
    home_x <- runif(1, 0.1, 0.9)
    home_y <- runif(1, 0.1, 0.9)
    
    pop$household_id[household_members] <- household_counter
    pop$household_x[household_members] <- home_x
    pop$household_y[household_members] <- home_y
    
    # Store household info for visualization
    household_info <- rbind(household_info, 
                            data.frame(household_id = household_counter,
                                       home_x = home_x,
                                       home_y = home_y,
                                       size = length(household_members)))
    
    household_counter <- household_counter + 1
    i <- i + household_size
  }
}

# -------------------------
# SUPERSPREADER EVENT TRACKING
# -------------------------
if (use_superspreader) {
  superspreader_active <- FALSE
  superspreader_timer <- 0
}

# -------------------------
# SIMULATION
# -------------------------
frames <- vector("list", nsteps)

for (t in 1:nsteps) {
  
  # CENTRAL LOCATION LOGIC
  if (use_central_location) {
    # Check if agents should start visiting central location
    for (i in 1:n) {
      if (!pop$visiting_central[i] && runif(1) < visit_probability) {
        pop$visiting_central[i] <- TRUE
        pop$visit_timer[i] <- visit_duration
      }
    }
    
    # Update movement for visiting agents
    for (i in 1:n) {
      if (pop$visiting_central[i]) {
        # Move toward center of central location
        target_x <- mean(central_location_x)
        target_y <- mean(central_location_y)
        
        # Calculate direction to target
        dx_to_target <- target_x - pop$x[i]
        dy_to_target <- target_y - pop$y[i]
        dist_to_target <- sqrt(dx_to_target^2 + dy_to_target^2)
        
        if (dist_to_target > 0.01) {
          # Move toward target at 2x normal speed
          pop$dx[i] <- (dx_to_target / dist_to_target) * speed * 2
          pop$dy[i] <- (dy_to_target / dist_to_target) * speed * 2
        } else {
          # At target, move slowly within central location
          pop$dx[i] <- runif(1, -speed*0.5, speed*0.5)
          pop$dy[i] <- runif(1, -speed*0.5, speed*0.5)
        }
        
        # Countdown visit timer
        pop$visit_timer[i] <- pop$visit_timer[i] - 1
        
        # If visit complete, return to random movement
        if (pop$visit_timer[i] <= 0) {
          pop$visiting_central[i] <- FALSE
          pop$dx[i] <- runif(1, -speed, speed)
          pop$dy[i] <- runif(1, -speed, speed)
        }
      }
    }
  }
  
  # SUPERSPREADER EVENT LOGIC
  if (use_superspreader) {
    # Check if a new event should start
    if (!superspreader_active && runif(1) < superspreader_frequency) {
      superspreader_active <- TRUE
      superspreader_timer <- superspreader_duration
    }
    
    # If event is active
    if (superspreader_active) {
      # Countdown timer
      superspreader_timer <- superspreader_timer - 1
      
      # End event if timer expires
      if (superspreader_timer <= 0) {
        superspreader_active <- FALSE
        # Release all agents from event
        pop$at_superspreader <- FALSE
        pop$superspreader_timer <- 0
      } else {
        # Agents decide to join the event (not quarantined agents)
        for (i in 1:n) {
          if (!pop$at_superspreader[i] && !pop$in_quarantine[i] && runif(1) < superspreader_attraction) {
            pop$at_superspreader[i] <- TRUE
            pop$superspreader_timer[i] <- superspreader_timer
            pop$visiting_central[i] <- FALSE  # Stop visiting central location
            pop$visit_timer[i] <- 0
          }
        }
        
        # Update movement for agents at superspreader event
        for (i in 1:n) {
          if (pop$at_superspreader[i]) {
            # Move toward center of superspreader location
            target_x <- mean(superspreader_x)
            target_y <- mean(superspreader_y)
            
            # Calculate direction to target
            dx_to_target <- target_x - pop$x[i]
            dy_to_target <- target_y - pop$y[i]
            dist_to_target <- sqrt(dx_to_target^2 + dy_to_target^2)
            
            if (dist_to_target > 0.01) {
              # Move toward event at 2.5x normal speed
              pop$dx[i] <- (dx_to_target / dist_to_target) * speed * 2.5
              pop$dy[i] <- (dy_to_target / dist_to_target) * speed * 2.5
            } else {
              # At event, move within the area
              pop$dx[i] <- runif(1, -speed*0.4, speed*0.4)
              pop$dy[i] <- runif(1, -speed*0.4, speed*0.4)
            }
            
            # Countdown individual timer
            pop$superspreader_timer[i] <- pop$superspreader_timer[i] - 1
            
            # Leave event when timer expires
            if (pop$superspreader_timer[i] <= 0) {
              pop$at_superspreader[i] <- FALSE
              pop$dx[i] <- runif(1, -speed, speed)
              pop$dy[i] <- runif(1, -speed, speed)
            }
          }
        }
      }
    }
  }
  
  # QUARANTINE PROTOCOL LOGIC
  if (use_quarantine) {
    # Check if infected agents should be detected and quarantined
    for (i in 1:n) {
      # Only check symptomatic infected agents not already in quarantine
      # Asymptomatic carriers are not detected
      if (pop$status[i] == "I" && !pop$in_quarantine[i] && !pop$quarantine_eligible[i]) {
        # Skip asymptomatic carriers - they won't be detected
        if (use_asymptomatic && pop$is_asymptomatic[i]) {
          next
        }
        
        time_since_infection <- t - pop$infected_time[i]
        
        # After detection delay, agent becomes eligible for quarantine
        if (time_since_infection >= detection_delay) {
          # Check if agent is successfully detected (based on effectiveness)
          if (runif(1) < quarantine_effectiveness) {
            pop$quarantine_eligible[i] <- TRUE
            pop$in_quarantine[i] <- TRUE
            pop$visiting_central[i] <- FALSE  # Stop visiting central location if quarantined
            pop$visit_timer[i] <- 0
          }
        }
      }
      
      # Quarantine escape logic
      if (pop$in_quarantine[i] && runif(1) < quarantine_leakiness) {
        pop$in_quarantine[i] <- FALSE
      }
      
      # Release from quarantine upon recovery
      if (pop$status[i] == "R" && pop$in_quarantine[i]) {
        pop$in_quarantine[i] <- FALSE
        pop$quarantine_eligible[i] <- FALSE
      }
    }
    
    # Update movement for quarantined agents
    for (i in 1:n) {
      if (pop$in_quarantine[i]) {
        # Move toward center of quarantine zone
        target_x <- mean(quarantine_x)
        target_y <- mean(quarantine_y)
        
        # Calculate direction to target
        dx_to_target <- target_x - pop$x[i]
        dy_to_target <- target_y - pop$y[i]
        dist_to_target <- sqrt(dx_to_target^2 + dy_to_target^2)
        
        if (dist_to_target > 0.01) {
          # Move toward quarantine zone at 3x normal speed
          pop$dx[i] <- (dx_to_target / dist_to_target) * speed * 3
          pop$dy[i] <- (dy_to_target / dist_to_target) * speed * 3
        } else {
          # At quarantine zone, move slowly within it
          pop$dx[i] <- runif(1, -speed*0.3, speed*0.3)
          pop$dy[i] <- runif(1, -speed*0.3, speed*0.3)
          
          # Keep agents within quarantine bounds
          pop$x[i] <- pmax(quarantine_x[1], pmin(quarantine_x[2], pop$x[i]))
          pop$y[i] <- pmax(quarantine_y[1], pmin(quarantine_y[2], pop$y[i]))
        }
      }
    }
  }
  
  # SOCIAL DISTANCING LOGIC (Household-based)
  if (use_social_distancing && t >= social_distancing_start) {
    # Agents in households stay close to home, with occasional essential trips
    household_agents <- !is.na(pop$household_id) & 
      !pop$in_quarantine & 
      !pop$at_superspreader & 
      !pop$visiting_central &
      pop$status != "D"
    
    for (i in which(household_agents)) {
      # Check if agent should start an essential trip
      if (!pop$on_essential_trip[i] && runif(1) < essential_trip_probability) {
        pop$on_essential_trip[i] <- TRUE
        pop$essential_trip_timer[i] <- essential_trip_duration
        # Start moving in random direction
        pop$dx[i] <- runif(1, -speed, speed)
        pop$dy[i] <- runif(1, -speed, speed)
      }
      
      # Handle agents on essential trips
      if (pop$on_essential_trip[i]) {
        pop$essential_trip_timer[i] <- pop$essential_trip_timer[i] - 1
        
        # End trip and return home
        if (pop$essential_trip_timer[i] <= 0) {
          pop$on_essential_trip[i] <- FALSE
        }
      } else {
        # Agent is at home - stay near household location with minimal movement
        # Calculate direction back to home
        dx_to_home <- pop$household_x[i] - pop$x[i]
        dy_to_home <- pop$household_y[i] - pop$y[i]
        dist_to_home <- sqrt(dx_to_home^2 + dy_to_home^2)
        
        if (dist_to_home > household_radius) {
          # Move back toward home much faster (3x speed instead of 0.5x)
          pop$dx[i] <- (dx_to_home / dist_to_home) * speed * 3
          pop$dy[i] <- (dy_to_home / dist_to_home) * speed * 3
        } else {
          # At home, minimal random movement within household radius
          pop$dx[i] <- runif(1, -speed*0.1, speed*0.1)
          pop$dy[i] <- runif(1, -speed*0.1, speed*0.1)
        }
      }
    }
  }
  
  # MOVEMENT UPDATE
  # Only update position for agents that are not dead
  alive_agents <- pop$status != "D"
  pop$x[alive_agents] <- pmin(pmax(pop$x[alive_agents] + pop$dx[alive_agents], 0), 1)
  pop$y[alive_agents] <- pmin(pmax(pop$y[alive_agents] + pop$dy[alive_agents], 0), 1)
  
  # BOUNDARY BOUNCING (only for non-visiting, non-quarantined, and non-superspreader agents)
  if (use_central_location || use_quarantine || use_superspreader) {
    non_special <- !pop$visiting_central & !pop$in_quarantine & !pop$at_superspreader
    pop$dx[non_special & pop$x %in% c(0, 1)] <- -pop$dx[non_special & pop$x %in% c(0, 1)]
    pop$dy[non_special & pop$y %in% c(0, 1)] <- -pop$dy[non_special & pop$y %in% c(0, 1)]
  } else {
    pop$dx[pop$x %in% c(0, 1)] <- -pop$dx[pop$x %in% c(0, 1)]
    pop$dy[pop$y %in% c(0, 1)] <- -pop$dy[pop$y %in% c(0, 1)]
  }
  
  # INFECTION LOGIC
  infected <- pop[pop$status == "I", ]
  susceptible <- pop[pop$status == "S", ]
  
  # Add recovered individuals who can be reinfected (if feature enabled)
  if (use_reinfection) {
    recovered_eligible <- pop[pop$status == "R" & 
                                !is.na(pop$recovery_time_stamp) & 
                                (t - pop$recovery_time_stamp) >= reinfection_delay, ]
    # Combine susceptible and eligible recovered
    susceptible <- rbind(susceptible, recovered_eligible)
  }
  
  if (nrow(infected) > 0 && nrow(susceptible) > 0) {
    for (i in seq_len(nrow(infected))) {
      distances <- sqrt((susceptible$x - infected$x[i])^2 + (susceptible$y - infected$y[i])^2)
      
      # Adjust infection probability based on asymptomatic status
      effective_infection_prob <- infection_prob
      if (use_asymptomatic && infected$is_asymptomatic[i]) {
        effective_infection_prob <- infection_prob * asymptomatic_infectiousness
      }
      
      # Further adjust for reinfection susceptibility
      infection_probs <- rep(effective_infection_prob, length(distances))
      if (use_reinfection) {
        # Reduce probability for previously recovered individuals
        recovered_mask <- susceptible$status == "R"
        infection_probs[recovered_mask] <- infection_probs[recovered_mask] * reinfection_susceptibility
      }
      
      to_infect <- which(distances < infection_radius & runif(length(distances)) < infection_probs)
      if (length(to_infect) > 0) {
        newly_infected_ids <- susceptible$id[to_infect]
        pop$status[pop$id %in% newly_infected_ids] <- "I"
        pop$infected_time[pop$id %in% newly_infected_ids] <- t
        pop$infected_by[pop$id %in% newly_infected_ids] <- infected$id[i]
        pop$times_infected[pop$id %in% newly_infected_ids] <- 
          pop$times_infected[pop$id %in% newly_infected_ids] + 1
        
        # Reset asymptomatic status for reinfections (new infection, new outcome)
        pop$is_asymptomatic[pop$id %in% newly_infected_ids] <- FALSE
        
        # Determine if newly infected agents are asymptomatic
        if (use_asymptomatic) {
          for (new_id in newly_infected_ids) {
            if (runif(1) < asymptomatic_rate) {
              pop$is_asymptomatic[pop$id == new_id] <- TRUE
            }
          }
        }
        
        # Determine if newly infected agents need hospitalization (if feature enabled)
        if (use_hospital_capacity) {
          for (new_id in newly_infected_ids) {
            if (runif(1) < hospitalization_rate) {
              pop$needs_hospitalization[pop$id == new_id] <- TRUE
            }
          }
        }
        
        pop$infections_caused[pop$id == infected$id[i]] <- 
          pop$infections_caused[pop$id == infected$id[i]] + length(to_infect)
      }
    }
  }
  
  # HOSPITAL CAPACITY MANAGEMENT
  if (use_hospital_capacity) {
    # Check who needs hospital admission (infected for 3+ days and needs hospitalization)
    needs_admission <- pop$status == "I" & 
      pop$needs_hospitalization & 
      !pop$in_hospital &
      (t - pop$infected_time) >= 3
    
    if (any(needs_admission)) {
      # Count current hospital occupancy
      current_occupancy <- sum(pop$in_hospital)
      available_beds <- hospital_beds - current_occupancy
      
      # Admit as many as possible
      admission_candidates <- which(needs_admission)
      if (length(admission_candidates) > 0) {
        to_admit <- head(admission_candidates, available_beds)
        pop$in_hospital[to_admit] <- TRUE
        pop$hospital_admission_time[to_admit] <- t
        
        # Move hospitalized agents to hospital zone
        for (idx in to_admit) {
          pop$x[idx] <- runif(1, hospital_x[1], hospital_x[2])
          pop$y[idx] <- runif(1, hospital_y[1], hospital_y[2])
          pop$dx[idx] <- 0  # Stop movement
          pop$dy[idx] <- 0
        }
      }
    }
    
    # Keep hospitalized infected patients in hospital zone with minimal movement
    hospitalized <- which(pop$in_hospital & pop$status == "I")
    if (length(hospitalized) > 0) {
      for (idx in hospitalized) {
        # Stay within hospital bounds
        pop$x[idx] <- pmax(hospital_x[1], pmin(hospital_x[2], pop$x[idx]))
        pop$y[idx] <- pmax(hospital_y[1], pmin(hospital_y[2], pop$y[idx]))
        # Minimal movement
        pop$dx[idx] <- runif(1, -speed*0.1, speed*0.1)
        pop$dy[idx] <- runif(1, -speed*0.1, speed*0.1)
      }
    }
    
    # Discharge recovered/dead patients from hospital quickly
    discharged <- which(pop$in_hospital & pop$status != "I")
    if (length(discharged) > 0) {
      for (idx in discharged) {
        # Move out of hospital quickly
        if (pop$x[idx] < mean(hospital_x)) {
          pop$dx[idx] <- -speed * 3
        } else {
          pop$dx[idx] <- speed * 3
        }
        if (pop$y[idx] < mean(hospital_y)) {
          pop$dy[idx] <- -speed * 3
        } else {
          pop$dy[idx] <- speed * 3
        }
      }
    }
    
    # Make non-hospitalized agents avoid hospital zone
    non_hospitalized <- which(!pop$in_hospital & pop$status != "D")
    if (length(non_hospitalized) > 0) {
      for (idx in non_hospitalized) {
        # Check if agent is in hospital zone
        in_hospital_x <- pop$x[idx] >= hospital_x[1] && pop$x[idx] <= hospital_x[2]
        in_hospital_y <- pop$y[idx] >= hospital_y[1] && pop$y[idx] <= hospital_y[2]
        
        if (in_hospital_x && in_hospital_y) {
          # Push agent out of hospital quickly
          if (pop$x[idx] < mean(hospital_x)) {
            pop$dx[idx] <- -speed * 2
          } else {
            pop$dx[idx] <- speed * 2
          }
          if (pop$y[idx] < mean(hospital_y)) {
            pop$dy[idx] <- -speed * 2
          } else {
            pop$dy[idx] <- speed * 2
          }
        }
      }
    }
  }
  
  # RECOVERY OR DEATH
  recovering_agents <- pop$status == "I" & (t - pop$infected_time) > recovery_time
  
  # Determine if mortality should occur (either from use_mortality OR use_hospital_capacity)
  mortality_enabled <- use_mortality || use_hospital_capacity
  
  if (mortality_enabled && any(recovering_agents)) {
    # Determine outcome for each recovering agent
    for (i in which(recovering_agents)) {
      # Determine mortality rate
      effective_mortality_rate <- 0
      
      # Hospital capacity scenario takes precedence if enabled
      if (use_hospital_capacity && pop$needs_hospitalization[i]) {
        # If needs hospital but not in hospital (overflow), use higher mortality
        if (!pop$in_hospital[i]) {
          effective_mortality_rate <- overflow_mortality_rate
        } else {
          # In hospital with care, use base mortality
          effective_mortality_rate <- base_mortality_rate
        }
      } else if (use_mortality) {
        # Standard mortality scenario (if hospital not enabled or doesn't need hospitalization)
        effective_mortality_rate <- mortality_rate
      }
      
      # Determine if agent dies or recovers
      if (runif(1) < effective_mortality_rate) {
        pop$status[i] <- "D"  # Dead
        pop$dx[i] <- 0  # Stop movement
        pop$dy[i] <- 0  # Stop movement
        # Free up hospital bed if was hospitalized
        if (use_hospital_capacity && pop$in_hospital[i]) {
          pop$in_hospital[i] <- FALSE
        }
      } else {
        pop$status[i] <- "R"  # Recovered
        pop$recovery_time_stamp[i] <- t  # Track recovery time for reinfection
        # Free up hospital bed if was hospitalized
        if (use_hospital_capacity && pop$in_hospital[i]) {
          pop$in_hospital[i] <- FALSE
        }
      }
    }
  } else {
    # If neither mortality scenario is enabled, everyone recovers
    pop$status[recovering_agents] <- "R"
    pop$recovery_time_stamp[recovering_agents] <- t  # Track recovery time for reinfection
    # Free up hospital beds for recovered
    if (use_hospital_capacity) {
      pop$in_hospital[recovering_agents] <- FALSE
    }
  }
  
  # Store superspreader event state for this frame (only if feature is enabled)
  if (use_superspreader) {
    pop$superspreader_event_active <- superspreader_active
  }
  
  frames[[t]] <- cbind(pop, time=t)
}

sim_data <- do.call(rbind, frames)
rownames(sim_data) <- NULL

# Explicitly sort by time to ensure frames are in correct order
sim_data <- sim_data %>% arrange(time, id)

# Calculate R0 (average infections caused by recovered individuals)
r0_calc <- sim_data %>%
  filter(status == "R") %>%
  group_by(time) %>%
  summarise(r0 = mean(infections_caused), .groups="drop")

# -------------------------
# LEFT BOX: STACKED S/I/R/D AREAS
# -------------------------
status_summary <- sim_data %>%
  group_by(time, status) %>%
  summarise(count=n(), .groups="drop") %>%
  complete(time=1:nsteps, status=c("S","I","R","D"), fill=list(count=0)) %>%
  arrange(time) %>%  # Explicitly sort by time after complete
  pivot_wider(names_from=status, values_from=count) %>%
  mutate(
    S_prop = S/n,
    I_prop = I/n,
    R_prop = R/n,
    D_prop = D/n,
    # Stack from bottom: D, R, I, S
    D_bottom = 0,
    D_top = D_prop,
    R_bottom = D_top,
    R_top = R_bottom + R_prop,
    I_bottom = R_top,
    I_top = I_bottom + I_prop,
    S_bottom = I_top,
    S_top = 1,
    x_box = (time-1)/(nsteps-1)
  ) %>%
  mutate(
    D_bottom_scaled = D_bottom,
    D_top_scaled    = D_top,
    R_bottom_scaled = R_bottom,
    R_top_scaled    = R_top,
    I_bottom_scaled = I_bottom,
    I_top_scaled    = I_top,
    S_bottom_scaled = S_bottom,
    S_top_scaled    = S_top
  ) %>%
  left_join(r0_calc, by="time")

# -------------------------
# Moving dots on top of areas (for LEFT chart)
# -------------------------
dot_positions <- status_summary %>%
  select(time, D_top_scaled, R_top_scaled, I_top_scaled, S_top_scaled, x_box) %>%
  pivot_longer(cols=c(D_top_scaled, R_top_scaled, I_top_scaled, S_top_scaled),
               names_to="status", values_to="y_dot") %>%
  mutate(
    status = case_when(
      status=="D_top_scaled" ~ "D",
      status=="R_top_scaled" ~ "R",
      status=="I_top_scaled" ~ "I",
      status=="S_top_scaled" ~ "S"
    )
  ) %>%
  arrange(time, status)  # Explicitly sort by time and status

# -------------------------
# Label data with proportions for sizing (scaled for 4K)
# -------------------------
label_data <- status_summary %>%
  select(time, S_prop, I_prop, R_prop, D_prop, S_bottom_scaled, S_top_scaled, 
         I_bottom_scaled, I_top_scaled, R_bottom_scaled, R_top_scaled,
         D_bottom_scaled, D_top_scaled) %>%
  pivot_longer(cols=c(S_prop, I_prop, R_prop, D_prop),
               names_to="status", values_to="proportion") %>%
  mutate(
    status = case_when(
      status=="S_prop" ~ "S",
      status=="I_prop" ~ "I",
      status=="R_prop" ~ "R",
      status=="D_prop" ~ "D"
    ),
    # Format label with percentage in brackets
    label = case_when(
      status=="S" ~ sprintf("Susceptible (%.0f%%)", proportion * 100),
      status=="I" ~ sprintf("Infected (%.0f%%)", proportion * 100),
      status=="R" ~ sprintf("Recovered (%.0f%%)", proportion * 100),
      status=="D" ~ sprintf("Dead (%.0f%%)", proportion * 100)
    ),
    # Position labels at midpoint of each section
    y_pos = case_when(
      status=="D" ~ (D_bottom_scaled + D_top_scaled) / 2,
      status=="R" ~ (R_bottom_scaled + R_top_scaled) / 2,
      status=="I" ~ (I_bottom_scaled + I_top_scaled) / 2,
      status=="S" ~ (S_bottom_scaled + S_top_scaled) / 2
    ),
    # Scaled up text size for 4K (adjusted for standard fonts: 7-21 instead of 10-28)
    text_size = 7 + (proportion * 14),
    # Bracket positions
    bracket_ymin = case_when(
      status=="D" ~ D_bottom_scaled,
      status=="R" ~ R_bottom_scaled,
      status=="I" ~ I_bottom_scaled,
      status=="S" ~ S_bottom_scaled
    ),
    bracket_ymax = case_when(
      status=="D" ~ D_top_scaled,
      status=="R" ~ R_top_scaled,
      status=="I" ~ I_top_scaled,
      status=="S" ~ S_top_scaled
    )
  ) %>%
  arrange(time, status)  # Explicitly sort by time and status

# Filter out Dead status if BOTH mortality and hospital capacity are disabled
if (!use_mortality && !use_hospital_capacity) {
  label_data <- label_data %>% filter(status != "D")
}

# -------------------------
# Create expanded ribbon data for each frame
# For each time point, include all ribbons up to that time
# -------------------------
ribbon_data_D <- status_summary %>%
  select(time, x_box, D_bottom_scaled, D_top_scaled) %>%
  group_by(time) %>%
  do({
    current_time <- .$time
    status_summary %>%
      filter(time <= current_time) %>%
      select(x_box, D_bottom_scaled, D_top_scaled) %>%
      mutate(time = current_time)  # Use 'time' instead of 'frame_time' for transition
  }) %>%
  ungroup() %>%
  arrange(time, x_box)  # Explicitly sort by time and x_box

ribbon_data_R <- status_summary %>%
  select(time, x_box, R_bottom_scaled, R_top_scaled) %>%
  group_by(time) %>%
  do({
    current_time <- .$time
    status_summary %>%
      filter(time <= current_time) %>%
      select(x_box, R_bottom_scaled, R_top_scaled) %>%
      mutate(time = current_time)  # Use 'time' instead of 'frame_time' for transition
  }) %>%
  ungroup() %>%
  arrange(time, x_box)  # Explicitly sort by time and x_box

ribbon_data_I <- status_summary %>%
  select(time, x_box, I_bottom_scaled, I_top_scaled) %>%
  group_by(time) %>%
  do({
    current_time <- .$time
    status_summary %>%
      filter(time <= current_time) %>%
      select(x_box, I_bottom_scaled, I_top_scaled) %>%
      mutate(time = current_time)  # Use 'time' instead of 'frame_time' for transition
  }) %>%
  ungroup() %>%
  arrange(time, x_box)  # Explicitly sort by time and x_box

ribbon_data_S <- status_summary %>%
  select(time, x_box, S_bottom_scaled, S_top_scaled) %>%
  group_by(time) %>%
  do({
    current_time <- .$time
    status_summary %>%
      filter(time <= current_time) %>%
      select(x_box, S_bottom_scaled, S_top_scaled) %>%
      mutate(time = current_time)  # Use 'time' instead of 'frame_time' for transition
  }) %>%
  ungroup() %>%
  arrange(time, x_box)  # Explicitly sort by time and x_box

# -------------------------
# RIGHT BOX DATA
# -------------------------
sim_plot_df <- sim_data %>%
  arrange(time, id) %>%  # Explicitly sort by time and id
  mutate(
    x_sim = 1.8 + x,
    # Create visual status: asymptomatic carriers shown as "A" instead of "I"
    visual_status = case_when(
      status == "I" & is_asymptomatic ~ "A",
      TRUE ~ status
    )
  )

circle_data_symptomatic <- sim_plot_df %>%
  filter(status=="I" & !is_asymptomatic) %>%
  select(time, x_sim, y, id)

circle_data_asymptomatic <- sim_plot_df %>%
  filter(status=="I" & is_asymptomatic) %>%
  select(time, x_sim, y, id)

text_data <- sim_data %>%
  group_by(time) %>%
  summarise(
    infected_count = sum(status=="I"),
    symptomatic_count = sum(status=="I" & !is_asymptomatic),
    asymptomatic_count = sum(status=="I" & is_asymptomatic),
    .groups="drop"
  ) %>%
  mutate(
    infected_label = if(use_asymptomatic) {
      paste0("Infected: ", infected_count, " (Symp: ", symptomatic_count, ", Asymp: ", asymptomatic_count, ")")
    } else {
      paste0("Number Infected = ", infected_count)
    }
  ) %>%
  left_join(r0_calc, by="time") %>%
  mutate(r0_label = ifelse(!is.na(r0) & r0 > 0, 
                           sprintf("R = %.2f", r0), 
                           "R = 0.00"))

# Use status_summary directly for vertical line (it already has time column)
status_summary_vline <- status_summary

# -------------------------
# HOSPITAL CAPACITY STATUS (for background color changes)
# -------------------------
hospital_status <- data.frame()
hospital_meter_data <- data.frame()
if (use_hospital_capacity) {
  # Track hospital occupancy at each timestep
  hospital_status <- sim_data %>%
    group_by(time) %>%
    summarise(
      occupancy = sum(in_hospital),
      at_capacity = occupancy >= hospital_beds,
      .groups = "drop"
    ) %>%
    arrange(time)  # Explicitly sort by time
  
  # Create hospital capacity meter data
  hospital_meter_data <- hospital_status %>%
    mutate(
      # Meter position (to the left of simulation)
      meter_x = 1.65,
      meter_bottom = 0.1,
      meter_top = 0.9,
      meter_width = 0.05,  # Made narrower
      
      # Calculate fill level based on occupancy
      fill_proportion = occupancy / hospital_beds,
      fill_height = (meter_top - meter_bottom) * fill_proportion,
      fill_top = meter_bottom + fill_height,
      
      # Color changes based on capacity
      fill_color = case_when(
        fill_proportion >= 1.0 ~ "#8c1f28",  # Deep red when full
        fill_proportion >= 0.8 ~ "#ff9900",  # Orange when 80%+
        TRUE ~ "#00c097"  # Green otherwise
      ),
      
      # Label showing occupancy
      meter_label = sprintf("%d/%d", occupancy, hospital_beds)
    ) %>%
    arrange(time)
  
  # Create shading overlay for stacked area chart when at capacity
  hospital_capacity_shading <- hospital_status %>%
    filter(at_capacity) %>%
    mutate(
      x_box = (time - 1) / (nsteps - 1)
    ) %>%
    arrange(time)
}

# -------------------------
# INTERVENTION START LINE DATA (animated)
# -------------------------
intervention_line <- data.frame()
if (use_social_distancing) {
  # Create line data that only appears from intervention start onwards
  intervention_line <- data.frame(
    time = social_distancing_start:nsteps,
    x_intervention = (social_distancing_start - 1) / (nsteps - 1)
  )
}

# -------------------------
# QUARANTINE START LINE DATA (when first agent enters quarantine)
# -------------------------
quarantine_start_line <- data.frame()
if (use_quarantine) {
  # Find first timestep when any agent is in quarantine
  first_quarantine <- sim_data %>%
    filter(in_quarantine == TRUE) %>%
    summarise(first_time = min(time)) %>%
    pull(first_time)
  
  if (length(first_quarantine) > 0 && !is.na(first_quarantine)) {
    quarantine_start_line <- data.frame(
      time = first_quarantine:nsteps,
      x_quarantine = (first_quarantine - 1) / (nsteps - 1)
    )
  }
}

# -------------------------
# SUPERSPREADER START LINE DATA (for every event occurrence)
# -------------------------
superspreader_lines <- data.frame()
if (use_superspreader) {
  # Find all timesteps when superspreader events START (transition from FALSE/NA to TRUE)
  superspreader_events <- sim_data %>%
    select(time, superspreader_event_active) %>%
    distinct() %>%
    arrange(time) %>%
    mutate(
      event_starts = !is.na(superspreader_event_active) & 
        superspreader_event_active == TRUE & 
        (is.na(lag(superspreader_event_active)) | lag(superspreader_event_active) == FALSE)
    ) %>%
    filter(event_starts == TRUE) %>%
    pull(time)
  
  if (length(superspreader_events) > 0) {
    # Create line data for each event
    superspreader_lines <- lapply(superspreader_events, function(event_time) {
      data.frame(
        time = event_time:nsteps,
        x_superspreader = (event_time - 1) / (nsteps - 1),
        event_id = event_time  # To create separate groups
      )
    }) %>% bind_rows()
  }
}

# -------------------------
# CENTRAL LOCATION RECTANGLE DATA (for visualization)
# -------------------------
if (use_central_location) {
  central_rect <- data.frame(
    xmin = 1.8 + central_location_x[1],
    xmax = 1.8 + central_location_x[2],
    ymin = central_location_y[1],
    ymax = central_location_y[2]
  )
}

# -------------------------
# QUARANTINE ZONE RECTANGLE DATA (for visualization)
# -------------------------
if (use_quarantine) {
  quarantine_rect <- data.frame(
    xmin = 1.8 + quarantine_x[1],
    xmax = 1.8 + quarantine_x[2],
    ymin = quarantine_y[1],
    ymax = quarantine_y[2]
  )
}

# -------------------------
# HOSPITAL ZONE RECTANGLE DATA (for visualization)
# -------------------------
if (use_hospital_capacity) {
  hospital_rect <- data.frame(
    xmin = 1.8 + hospital_x[1],
    xmax = 1.8 + hospital_x[2],
    ymin = hospital_y[1],
    ymax = hospital_y[2]
  )
}

# -------------------------
# SUPERSPREADER EVENT ZONE DATA (for visualization)
# -------------------------
superspreader_viz <- data.frame()  # Initialize as empty dataframe
if (use_superspreader) {
  # Create data for each frame showing if event is active
  superspreader_viz <- sim_data %>%
    select(time, superspreader_event_active) %>%
    distinct() %>%
    filter(superspreader_event_active)
  
  # Only add coordinates if there are active events
  if (nrow(superspreader_viz) > 0) {
    superspreader_viz <- superspreader_viz %>%
      mutate(
        xmin = 1.8 + superspreader_x[1],
        xmax = 1.8 + superspreader_x[2],
        ymin = superspreader_y[1],
        ymax = superspreader_y[2]
      )
  }
}

# -------------------------
# HOUSEHOLD SQUARES DATA (for visualization during social distancing)
# -------------------------
household_viz <- data.frame()  # Initialize as empty dataframe
if (use_social_distancing && exists("household_info")) {
  # Create household squares that appear from social distancing start to end of simulation
  household_viz <- expand.grid(
    time = social_distancing_start:nsteps,
    household_id = household_info$household_id
  ) %>%
    left_join(household_info, by = "household_id") %>%
    mutate(
      xmin = 1.8 + home_x - household_visual_size/2,
      xmax = 1.8 + home_x + household_visual_size/2,
      ymin = home_y - household_visual_size/2,
      ymax = home_y + household_visual_size/2
    )
}

# -------------------------
# COMBINED PLOT
# -------------------------
# Create parameter labels
param_labels <- c(
  sprintf("Population: %d", n),
  sprintf("Infection Radius: %.2f", infection_radius),
  sprintf("Infection Probability: %.0f%%", infection_prob * 100),
  sprintf("Recovery Time: %d", recovery_time),
  sprintf("Speed: %.3f", speed),
  sprintf("Initial: %d", initial_infected),
  sprintf("Central Location: %s", ifelse(use_central_location, "ON", "OFF")),
  sprintf("Quarantine: %s", ifelse(use_quarantine, "ON", "OFF")),
  sprintf("Asymptomatic: %s", ifelse(use_asymptomatic, "ON", "OFF")),
  sprintf("Superspreader: %s", ifelse(use_superspreader, "ON", "OFF"))
)

# Mortality parameter separate (for second row)
mortality_label <- sprintf("Mortality: %s", ifelse(use_mortality, "ON", "OFF"))

# Reinfection parameter separate (for third row)
reinfection_label <- sprintf("Reinfection: %s", ifelse(use_reinfection, "ON", "OFF"))

# Social distancing parameter separate (for second row)
social_distancing_label <- sprintf("Social Distancing: %s", ifelse(use_social_distancing, "ON", "OFF"))

# Hospital capacity parameter separate (for second row)
hospital_label <- sprintf("Hospital Capacity: %s", ifelse(use_hospital_capacity, "ON", "OFF"))

# Define gap size first (used in both row 1 and row 2)
gap_size <- 0.08  # Fixed gap between parameters

# Calculate positions for row 2 parameters with equal gaps
mortality_width <- nchar(mortality_label) * 0.012
reinfection_width <- nchar(reinfection_label) * 0.012
social_distancing_width <- nchar(social_distancing_label) * 0.012
x_position_mortality <- 0
x_position_reinfection <- x_position_mortality + mortality_width + gap_size
x_position_social_distancing <- x_position_reinfection + reinfection_width + gap_size
x_position_hospital <- x_position_social_distancing + social_distancing_width + gap_size

# Approximate text widths (in plot coordinates, rough estimate)
text_widths <- sapply(param_labels, nchar) * 0.012

# Calculate positions with equal gaps for row 1
x_positions <- numeric(10)
x_positions[1] <- 0
for(i in 2:10) {
  x_positions[i] <- x_positions[i-1] + text_widths[i-1] + gap_size
}

# Create background color data for hospital capacity alert
bg_rect_data <- data.frame()
# REMOVED: No longer using background color changes for hospital capacity

# Create hospital capacity meter data
hospital_meter_data <- data.frame()
if (use_hospital_capacity) {
  # Track hospital occupancy at each timestep
  hospital_status <- sim_data %>%
    group_by(time) %>%
    summarise(
      occupancy = sum(in_hospital),
      at_capacity = occupancy >= hospital_beds,
      .groups = "drop"
    ) %>%
    arrange(time)
  
  # Create hospital capacity meter data
  hospital_meter_data <- hospital_status %>%
    mutate(
      # Meter position (to the left of simulation)
      meter_x = 1.65,
      meter_bottom = 0.1,
      meter_top = 0.9,
      meter_width = 0.05,  # Made narrower (was 0.08)
      
      # Calculate fill level based on occupancy
      fill_proportion = occupancy / hospital_beds,
      fill_height = (meter_top - meter_bottom) * fill_proportion,
      fill_top = meter_bottom + fill_height,
      
      # Color changes based on capacity - using darker, more sophisticated red
      fill_color = case_when(
        fill_proportion >= 1.0 ~ "#8c1f28",  # Deep red when full
        fill_proportion >= 0.8 ~ "#ff9900",  # Orange when 80%+
        TRUE ~ "#00c097"  # Green otherwise
      ),
      
      # Label showing occupancy
      meter_label = sprintf("%d/%d", occupancy, hospital_beds)
    ) %>%
    arrange(time)
}

# -------------------------

p <- ggplot() +
  
  # PARAMETERS TEXT IN ONE ROW - Equal gaps between text
  annotate("text", x=x_positions[1], y=1.22, 
           label=param_labels[1],
           color="white", size=7, hjust=0) +
  annotate("text", x=x_positions[2], y=1.22, 
           label=param_labels[2],
           color="white", size=7, hjust=0) +
  annotate("text", x=x_positions[3], y=1.22, 
           label=param_labels[3],
           color="white", size=7, hjust=0) +
  annotate("text", x=x_positions[4], y=1.22, 
           label=param_labels[4],
           color="white", size=7, hjust=0) +
  annotate("text", x=x_positions[5], y=1.22, 
           label=param_labels[5],
           color="white", size=7, hjust=0) +
  annotate("text", x=x_positions[6], y=1.22, 
           label=param_labels[6],
           color="white", size=7, hjust=0) +
  annotate("text", x=x_positions[7], y=1.22, 
           label=param_labels[7],
           color=ifelse(use_central_location, "#6c8eff", "white"), 
           size=7, hjust=0) +
  annotate("text", x=x_positions[8], y=1.22, 
           label=param_labels[8],
           color=ifelse(use_quarantine, "#ff6b6b", "white"), 
           size=7, hjust=0) +
  annotate("text", x=x_positions[9], y=1.22, 
           label=param_labels[9],
           color=ifelse(use_asymptomatic, "#b968c7", "white"), 
           size=7, hjust=0) +
  annotate("text", x=x_positions[10], y=1.22, 
           label=param_labels[10],
           color=ifelse(use_superspreader, "#ffcc00", "white"), 
           size=7, hjust=0) +
  
  # MORTALITY PARAMETER - Second row, left-aligned with Population
  annotate("text", x=x_position_mortality, y=1.15, 
           label=mortality_label,
           color=ifelse(use_mortality, "#c8b4d6", "white"), 
           size=7, hjust=0) +
  
  # REINFECTION PARAMETER - Second row, with equal spacing
  annotate("text", x=x_position_reinfection, y=1.15, 
           label=reinfection_label,
           color=ifelse(use_reinfection, "#00c097", "white"), 
           size=7, hjust=0) +
  
  # SOCIAL DISTANCING PARAMETER - Second row, with equal spacing
  annotate("text", x=x_position_social_distancing, y=1.15, 
           label=social_distancing_label,
           color=ifelse(use_social_distancing, "#6c8eff", "white"), 
           size=7, hjust=0) +
  
  # HOSPITAL CAPACITY PARAMETER - Second row, with equal spacing
  annotate("text", x=x_position_hospital, y=1.15, 
           label=hospital_label,
           color=ifelse(use_hospital_capacity, "#ff6b6b", "white"), 
           size=7, hjust=0) +
  
  # LEFT CHART: stacked areas (bottom to top: D, R, I, S) - cumulative
  geom_ribbon(data=ribbon_data_D, 
              aes(x=x_box, ymin=D_bottom_scaled, ymax=D_top_scaled, group=1), 
              fill="#c8b4d6") +
  geom_ribbon(data=ribbon_data_R, 
              aes(x=x_box, ymin=R_bottom_scaled, ymax=R_top_scaled, group=1), 
              fill="#00c097") +
  geom_ribbon(data=ribbon_data_I, 
              aes(x=x_box, ymin=I_bottom_scaled, ymax=I_top_scaled, group=1), 
              fill="#d64550") +
  geom_ribbon(data=ribbon_data_S, 
              aes(x=x_box, ymin=S_bottom_scaled, ymax=S_top_scaled, group=1), 
              fill="#fcbb58") +
  
  # LEFT: Hospital capacity shading overlay (semi-transparent red when at capacity)
  {if(use_hospital_capacity && nrow(hospital_capacity_shading) > 0) {
    geom_rect(data=hospital_capacity_shading,
              aes(xmin=x_box, xmax=x_box + 1/(nsteps-1), ymin=0, ymax=1),
              fill="#8c1f28", alpha=0.25)
  }} +
  
  # LEFT: box border (scaled for 4K)
  annotate("rect", xmin=0, xmax=1, ymin=0, ymax=1, 
           fill=NA, color="white", size=2) +
  
  # LEFT: vertical line at current time (scaled for 4K) - SHORTENED to stop at y=1.08
  geom_segment(data=status_summary_vline, 
               aes(x=x_box, xend=x_box, y=0, yend=1.08, group=1),
               color="white", size=1.6) +
  
  # LEFT: animated vertical line marking social distancing intervention start (only appears at t=50+)
  {if(nrow(intervention_line) > 0) {
    geom_segment(data=intervention_line,
                 aes(x=x_intervention, xend=x_intervention, y=0, yend=1, group=1),
                 color="white", size=2, linetype="solid")
  }} +
  
  # LEFT: animated vertical line marking first quarantine (only appears when first agent quarantined)
  {if(nrow(quarantine_start_line) > 0) {
    geom_segment(data=quarantine_start_line,
                 aes(x=x_quarantine, xend=x_quarantine, y=0, yend=1, group=1),
                 color="white", size=2, linetype="solid")
  }} +
  
  # LEFT: animated vertical lines marking all superspreader events (one line per event)
  {if(nrow(superspreader_lines) > 0) {
    geom_segment(data=superspreader_lines,
                 aes(x=x_superspreader, xend=x_superspreader, y=0, yend=1, group=event_id),
                 color="white", size=2, linetype="solid")
  }} +
  
  # LEFT: Lines from origin to dots (trails) (scaled for 4K)
  geom_line(data=dot_positions, aes(x=x_box, y=y_dot, color=status, group=status), 
            size=2.4) +
  
  # LEFT: moving dots on the stacked areas (scaled for 4K)
  geom_point(data=dot_positions, aes(x=x_box, y=y_dot, color=status, group=status), 
             size=10) +
  
  # LEFT: Animated brackets - vertical lines (scaled for 4K)
  geom_segment(data=label_data,
               aes(x=1.02, xend=1.02, y=bracket_ymin, yend=bracket_ymax, color=status, group=status),
               size=3) +
  # LEFT: Bracket ends - top (scaled for 4K)
  geom_segment(data=label_data,
               aes(x=1.02, xend=1.04, y=bracket_ymax, yend=bracket_ymax, color=status, group=status),
               size=3) +
  # LEFT: Bracket ends - bottom (scaled for 4K)
  geom_segment(data=label_data,
               aes(x=1.02, xend=1.04, y=bracket_ymin, yend=bracket_ymin, color=status, group=status),
               size=3) +
  
  # LEFT: Animated labels with size based on proportion and percentage in brackets
  geom_text(data=label_data, 
            aes(x=1.08, y=y_pos, label=label, size=text_size, color=status, group=status),
            hjust=0) +
  
  scale_color_manual(values=c("S"="#fcbb58","I"="#d64550","R"="#00c097","A"="#b968c7","D"="#c8b4d6")) +
  scale_size_identity() +
  
  # RIGHT: SIR box (scaled for 4K)
  annotate("rect", xmin=1.8, xmax=2.8, ymin=0, ymax=1, 
           fill="black", color="white", size=2)

# Add central location rectangle if enabled
if (use_central_location) {
  p <- p + 
    annotate("rect", 
             xmin=central_rect$xmin, xmax=central_rect$xmax, 
             ymin=central_rect$ymin, ymax=central_rect$ymax,
             fill=NA, color="#6c8eff", size=1.5, linetype="dashed")
}

# Add quarantine zone rectangle if enabled
if (use_quarantine) {
  p <- p + 
    annotate("rect", 
             xmin=quarantine_rect$xmin, xmax=quarantine_rect$xmax, 
             ymin=quarantine_rect$ymin, ymax=quarantine_rect$ymax,
             fill=NA, color="#ff6b6b", size=1.5, linetype="dashed")
}

# Add hospital zone rectangle if enabled
if (use_hospital_capacity) {
  p <- p + 
    annotate("rect", 
             xmin=hospital_rect$xmin, xmax=hospital_rect$xmax, 
             ymin=hospital_rect$ymin, ymax=hospital_rect$ymax,
             fill=NA, color="#ff6b6b", size=1.5, linetype="solid")
}

# Add hospital capacity meter if enabled
if (nrow(hospital_meter_data) > 0) {
  p <- p +
    # Meter outline (empty container) - narrower now
    annotate("rect",
             xmin=1.65, xmax=1.65 + 0.05,
             ymin=0.1, ymax=0.9,
             fill=NA, color="white", size=1.5) +
    
    # Meter fill (animated, changes color based on capacity)
    geom_rect(data=hospital_meter_data,
              aes(xmin=meter_x, xmax=meter_x + meter_width,
                  ymin=meter_bottom, ymax=fill_top,
                  fill=fill_color),
              color=NA) +
    scale_fill_identity() +
    
    # Meter label showing occupancy
    geom_text(data=hospital_meter_data,
              aes(x=meter_x + meter_width/2, y=0.95, label=meter_label),
              color="white", size=9, fontface="bold") +
    
    # Meter title
    annotate("text", x=1.675, y=1.0, label="ICU BEDS",
             color="white", size=7, fontface="bold")
}

# Add superspreader event zone rectangle if enabled (only shows when active)
if (nrow(superspreader_viz) > 0) {
  p <- p + 
    geom_rect(data=superspreader_viz,
              aes(xmin=xmin, xmax=xmax, ymin=ymin, ymax=ymax),
              fill="#ffcc00", color="#ffcc00", alpha=0.15, size=2, linetype="solid")
}

# Add household squares during social distancing period
if (nrow(household_viz) > 0) {
  p <- p + 
    geom_rect(data=household_viz,
              aes(xmin=xmin, xmax=xmax, ymin=ymin, ymax=ymax),
              fill=NA, color="#6c8eff", alpha=0.5, size=0.8, linetype="solid")
}

p <- p +
  # RIGHT: moving dots (agents) (scaled for 4K)
  geom_point(data=sim_plot_df, aes(x=x_sim, y=y, color=visual_status, group=id), 
             size=6, alpha=0.85)

# Add infection circles only if there are infected individuals
if (nrow(circle_data_symptomatic) > 0) {
  p <- p +
    # RIGHT: infection circles for symptomatic (red)
    geom_circle(data=circle_data_symptomatic, 
                aes(x0=x_sim, y0=y, r=infection_radius, group=id),
                color="#d64550", alpha=0.25, size=1.6, fill=NA)
}

if (nrow(circle_data_asymptomatic) > 0) {
  p <- p +
    # RIGHT: infection circles for asymptomatic (purple)
    geom_circle(data=circle_data_asymptomatic, 
                aes(x0=x_sim, y0=y, r=infection_radius, group=id),
                color="#b968c7", alpha=0.25, size=1.6, fill=NA)
}

p <- p +
  
  # RIGHT: Number Infected label (scaled for 4K - adjusted from 16 to 12 for standard fonts)
  geom_text(data=text_data, aes(x=2.3, y=1.10, label=infected_label, group=1),
            color="#d64550", size=12) +
  
  # RIGHT: R0 label (scaled for 4K - adjusted from 16 to 12 for standard fonts)
  geom_text(data=text_data, aes(x=2.3, y=-0.08, label=r0_label, group=1),
            color="white", size=12) +
  
  coord_fixed(ratio=1, xlim=c(-0.05,2.9), ylim=c(-0.15,1.30), expand=FALSE) +
  theme_void() +
  theme(legend.position="none", 
        plot.background=element_rect(fill="black", color=NA)) +
  
  transition_manual(frames = time, cumulative = FALSE) +
  ease_aes('linear')

# -------------------------
# ANIMATE - 4K OUTPUT
# -------------------------
output_filename <- paste0("sir_animation_4k",
                          ifelse(use_central_location, "_central", ""),
                          ifelse(use_quarantine, "_quarantine", ""),
                          ifelse(use_asymptomatic, "_asymptomatic", ""),
                          ifelse(use_superspreader, "_superspreader", ""),
                          ifelse(use_mortality, "_mortality", ""),
                          ifelse(use_reinfection, "_reinfection", ""),
                          ifelse(use_social_distancing, "_socialdist", ""),
                          ifelse(use_hospital_capacity, "_hospital", ""),
                          ".mp4")

animate(p, nframes=nsteps, fps=30,
        width=3840, height=2160, res=150,
        renderer = av_renderer(output_filename))