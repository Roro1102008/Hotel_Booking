Decision Tree
First, I loaded the cleaned dataset (6,154 rows) and used the useful columns for prediction like (Booking Lead Days), while making sure there are no columns that directly give away the cancellation. Then, I used set.seed(123) and split the data into 70% for training (4,307 rows) and 30% for testing (1,847 rows).
I built the tree on the training data using the rpart function with minsplit = 3 so it only splits nodes with at least 3 rows, and plotted it using rpart.plot. Finally, I tested the tree on the 30% test data to get the confusion matrix and calculate the accuracy (68.4%).

 


 
Q1 -The decision tree was trained on 70% of the data and tested on the remaining 30% (1847 records).
The model achieved an  accuracy of 68.4%, correctly classifying 1264 of the 1847 test bookings        (1264 = 1195 + 69) .
It made two kinds of errors: it said 551 real cancellations would not happen and it said 32 bookings would be canceled when they were not . 
This happens because most bookings are not canceled, so the tree predicts "No" most of the time and does badly on the "Yes" class .

Q2- The tree used only one variable: Booking Lead Days 
Bookings made less than 18 days before arrival are usually not canceled "No"
Bookings made 262 days or more before arrival are canceled "Yes" 65% of the time.
Bookings in between are usually not canceled "No" .
 So the time between booking and arrival is the main reason for the prediction .

Q3-  Imbalanced data: Most bookings (68%) are not canceled, so the tree prefers predicting "No" and misses many real cancellations.
Greedy algorithm: The tree picks the best split at each single step instead of looking for the best overall tree.
Parameter sensitivity: Changing settings like minsplit or the train/test split (70%/30%) can change the tree structure and its accuracy.






