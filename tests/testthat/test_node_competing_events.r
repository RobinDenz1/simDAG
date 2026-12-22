
test_that("general test case", {

  set.seed(3545)

  prob_death_illness <- function(data, sim_time) {

    # simply repeat the same probabilities for everyone
    n <- nrow(data)
    p_mat <- matrix(c(rep(0.9, n), rep(0.005, n), rep(0.005, n)),
                    byrow = FALSE, ncol=3)

    return(p_mat)
  }

  dag <- empty_dag() +
    node_td("death_illness", type="competing_events",
            prob_fun=prob_death_illness,
            event_duration=c(Inf, Inf))
  sim <- sim_discrete_time(dag, n_sim=10, max_t=50)

  expect_equal(colnames(sim$data), c(".id", "death_illness_event",
                                     "death_illness_time"))
  expect_true(nrow(sim$data)==10)

  ## making one of the event-types terminal and the other recurrent
  dag <- empty_dag() +
    node_td("death_illness", type="competing_events",
            prob_fun=prob_death_illness,
            event_duration=c(15, Inf))


  sim <- sim_discrete_time(dag, n_sim=10, max_t=50)

  expect_equal(colnames(sim$data), c(".id", "death_illness_event",
                                     "death_illness_time"))
  expect_true(nrow(sim$data)==10)
})


test_that("event-specific durations are respected for ongoing competing events", {

  # Three individuals with different event histories:
  # - Individual 1: event type 1, started at t = 1 (duration = 3)
  # - Individual 2: event type 2, started at t = 1 (duration = 4)
  # - Individual 3: event type 1, started at t = 2 (duration = 3)
  #
  # At t = 4, individual 1 should no longer experience the event,
  # whereas individuals 2 and 3 should still experience their events.

  data <- data.table(
    .id = 1:3,
    competing_event = c(1L, 2L, 1L),
    competing_time = c(1L, 1L, 2L)
  )

  # Force the probability of a new event to zero.
  # This ensures that only the handling of ongoing events is tested.
  prob_fun <- function(data) {
    cbind(
      rep(1, nrow(data)),
      rep(0, nrow(data)),
      rep(0, nrow(data))
    )
  }

  out <- node_competing_events(
    data = data,
    parents = character(0),
    sim_time = 4,
    name = "competing",
    prob_fun = prob_fun,
    event_duration = c(3, 4),
    immunity_duration = 5,
    save_past_events = FALSE,
    envir = new.env()
  )

  # Individual 1 has reached the end of event type 1's duration.
  # Individuals 2 and 3 should still experience their respective events.
  expect_equal(out$competing_event, c(0, 2, 1))

  # The original event times should be retained during the immunity period.
  expect_equal(out$competing_time, c(1L, 1L, 2L))
})
