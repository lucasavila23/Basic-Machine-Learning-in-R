# models/08_neural_network.R - Neural network (mlpML)
# Run from the 10_Final_Project folder: Rscript models/08_neural_network.R
#
# The inputs go through weights into the neurons of the hidden layer and then to the output,
# so it can find non-linear patterns, but it is hard to interpret why it gives a prediction.
# We tune layer1 (neurons in one hidden layer: 1, 3, 5 or 7) and keep layer2 and layer3 at 0.
# With only ~660 applicants to train on, more neurons can overfit. We standardize the data (center and scale)

source("models/00_setup.R")

set.seed(123)
nn_model = train(credit_risk ~ ., data = train, method = "mlpML", metric = "ROC",
                 trControl = trControl,
                 preProcess = c("center", "scale"),
                 tuneGrid = expand.grid(layer1 = c(1, 3, 5, 7), layer2 = 0, layer3 = 0))
print(nn_model)

save_results(nn_model, "Neural network", "neural_network", "08")
