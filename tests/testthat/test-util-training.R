test_that("weight decay shrinks weights that get no gradient (#25)", {
  # Strategy: a single weight of 1 with a loss that does not depend on it.
  # Its gradient is 0, so only the decoupled weight decay changes it: one
  # update with learning rate 0.1 and strength 0.5 multiplies it by
  # 1 - 0.1 * 0.5 = 0.95.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # One weight of 1
  weight <- torch::torch_ones(1L, requires_grad = TRUE)
  # Optimizer with learning rate 0.1 and weight decay 0.5
  optimizer <- training_optimizer(list(weight), lr = 0.1, weight_decay = 0.5)
  # A loss that does not depend on the weight gives a gradient of 0
  optimizer$zero_grad()
  loss <- (weight * 0)$sum()
  loss$backward()
  # One update
  optimizer$step()

  # The weight shrank by the factor 0.95
  expect_equal(weight$item(), 0.95, tolerance = 1e-6)
})

test_that("participants are held out within sites and sites with one participant stay in training (#25)", {
  # Strategy: one site with a single participant and two sites with ten.
  # Holding out a share of 0.2 must take exactly two participants from each
  # of the larger sites and none from the single-participant site.

  # Site of every participant: A has 1, B and C have 10 each
  site_id <- c("A", rep("B", 10L), rep("C", 10L))
  # Hold out a share of 0.2
  set.seed(1)
  held_out <- split_participants(site_id, share = 0.2)

  # The participant of site A stays in training
  expect_false(held_out[site_id == "A"])
  # Two participants of site B are held out
  expect_equal(sum(held_out[site_id == "B"]), 2L)
  # Two participants of site C are held out
  expect_equal(sum(held_out[site_id == "C"]), 2L)
})

test_that("training stops after patience epochs without improvement and keeps the best epoch (#25)", {
  # Strategy: validation losses that improve until epoch 3 and then rise.
  # With a patience of 2, training continues after epoch 4 and stops after
  # epoch 5, keeping epoch 3.

  # Losses up to epoch 4: only one epoch without improvement
  losses_epoch4 <- c(5, 4, 3, 3.5)
  # Training continues
  expect_null(early_stop_epoch(losses_epoch4, patience = 2L))

  # Losses up to epoch 5: two epochs without improvement
  losses_epoch5 <- c(5, 4, 3, 3.5, 3.6)
  # Training stops and keeps epoch 3
  expect_equal(early_stop_epoch(losses_epoch5, patience = 2L), 3L)
})

test_that("improvements smaller than the tolerance do not count and the best epoch is the earliest close to the lowest loss (#25)", {
  # Strategy: validation losses that fall clearly until epoch 3 (5.00) and
  # then only by tiny steps to 4.96 at epoch 6. With a tolerance of 1%, the
  # tiny steps are no improvement, so training stops after a patience of 3
  # epochs, and epoch 3 is within 1% of the lowest loss: the elbow is kept.
  # Without tolerance, every tiny step counts and training goes on.

  # Clear improvements until epoch 3, then tiny ones
  losses <- c(10, 6, 5, 4.98, 4.97, 4.96)

  # With a tolerance of 1%: stop and keep epoch 3, not epoch 6
  expect_equal(early_stop_epoch(losses, patience = 3L, tolerance = 0.01), 3L)
  # Without tolerance: training continues
  expect_null(early_stop_epoch(losses, patience = 3L, tolerance = 0))
  # Epochs 3 to 6 are within 1% of the lowest loss
  expect_equal(near_best(losses, tolerance = 0.01),
               c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE))
})

test_that("the tolerance is relative to the absolute loss, also for negative losses", {
  losses <- c(-1, -2, -2.01, -2.015)
  expect_equal(best_epoch(losses, tolerance = 0.01), 2L)
  expect_equal(early_stop_epoch(losses, patience = 2L, tolerance = 0.01), 2L)
})

test_that("no participant is held out with a share of 0 and every site keeps one", {
  expect_false(any(split_participants(c("A", "A", "B"), share = 0)))
  set.seed(1)
  expect_equal(sum(split_participants(c("A", "A"), share = 0.99)), 1L)
})
