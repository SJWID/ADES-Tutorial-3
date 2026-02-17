# Prepare the event logs per product
# Product X/Y - log preparation
Event.log <- function(Sim.Data, product){
  
reshaped.arrivals <- 
  
  if (product == "X") {
    Sim.Data %>% mutate(activity_instance_id = row_number())%>% 
  mutate(order = case_when(resource == "Worker1.X" ~ 1,
                           resource == "Worker2.X" ~ 2,
                           resource == "Worker3.X" ~ 3)) %>% 
  mutate(resource = case_when(resource == "Worker1.X" ~ "Step.1.X",
                              resource == "Worker2.X" ~ "Step.2.X",
                              resource == "Worker3.X" ~ "Step.3.X")) %>% 
  tidyr::separate(name, into = c("Letters", "Figures"), sep = "(?<=\\D)(?=\\d)", remove = FALSE) %>%
  pivot_longer(cols = c(start_time, end_time), names_to = "time_type", values_to = "time_value") %>%
  mutate(lifecycle = case_when(time_type == "start_time" ~ "start", time_type == "end_time" ~ "complete")) %>%
  mutate(timestamp = lubridate::now() + ddays(time_value))
  } else {
    Sim.Data %>% mutate(activity_instance_id = row_number())%>% 
      mutate(order = case_when(resource == "Worker1.Y" ~ 1,
                               resource == "Worker2.Y" ~ 2,
                               resource == "Worker3.Y" ~ 3)) %>%
      mutate(resource = case_when(resource == "Worker1.Y" ~ "Step.1.Y",
                                  resource == "Worker2.Y" ~ "Step.2.Y",
                                  resource == "Worker3.Y" ~ "Step.3.Y")) %>% 
      tidyr::separate(name, into = c("Letters", "Figures"), sep = "(?<=\\D)(?=\\d)", remove = FALSE) %>%
      pivot_longer(cols = c(start_time, end_time), names_to = "time_type", values_to = "time_value") %>%
      mutate(lifecycle = case_when(time_type == "start_time" ~ "start", time_type == "end_time" ~ "complete")) %>%
      mutate(timestamp = lubridate::now() + ddays(time_value))
    } 

# Product X/Y - event log definition

eventlog <- reshaped.arrivals %>% eventlog(
  case_id = "Figures",
  activity_id = "resource",
  activity_instance_id = "activity_instance_id",
  lifecycle_id = "lifecycle",
  timestamp = "timestamp",
  resource_id = "name",
  order = "order"
)
return(eventlog)}