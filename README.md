# Book recommender, and older practice work

The main project here is a book recommender. The rest are course exercises and older notebooks, kept as they were and listed further down with their state.

## Book recommender

Give it a book and it returns the books that the same readers scored in a similar way.

![Closest matches to Where the Heart Is](book_recommender/recommendations.png)

**Does it work?** I hid one book that each of 604 readers had scored 7 or higher, rebuilt the table without it, and checked whether it came back in that reader's top 10.

| Method | First draw | Average of 20 draws | Range |
|---|---|---|---|
| Nearest neighbours | 13.7% | 13.0% | 10.4% to 16.2% |
| List of the most-rated books | 8.8% | 6.9% | 5.8% to 9.1% |
| Guessing | about 1.5% | | |

It beats the plain list, but most readers still do not get their hidden book back.

### Run it

[Open the notebook in Colab](https://colab.research.google.com/github/Ndifreke000/Portfolio_Projects/blob/main/Book_Recommendation_System_Report_and_ImplementationUsingKNN.ipynb), or read the [saved copy with its results](Book_Recommendation_System_Report_and_ImplementationUsingKNN.ipynb).

The same method is also a small script. The first run downloads 26 MB.

```bash
git clone https://github.com/Ndifreke000/Portfolio_Projects.git
cd Portfolio_Projects
pip install -r book_recommender/requirements.txt
python book_recommender/recommend.py "The Da Vinci Code"
python book_recommender/recommend.py --evaluate
python -m unittest discover -s book_recommender
```

Part of a title is enough if only one book matches. If several match, or the spelling is off, it lists close titles instead of guessing. The tests use a tiny invented table and need no download.

### How it works

1. Keep readers with at least 200 ratings and book editions with at least 100. That leaves 49,136 rows, 673 books and 888 readers.
2. Make a table with one row per book and one column per reader.
3. Compare books by cosine similarity and return the closest.

### Data

The [Book-Crossing dataset](https://grouplens.org/datasets/book-crossing/), collected in 2004 by Cai-Nicolas Ziegler and downloaded from freeCodeCamp's copy. Copies of its terms say it is free for research use if this paper is cited; I could not open the original page to confirm. The data is not stored in this repository.

> Ziegler, McNee, Konstan and Lausen (2005), Improving Recommendation Lists Through Topic Diversification, WWW '05.

The brief comes from freeCodeCamp's [Machine Learning with Python](https://www.freecodecamp.org/learn/machine-learning-with-python/) course. The hidden-book check is my addition.

### Limits

- Only 12,425 of the 49,136 rows have a score from 1 to 10. The rest are zeros, which mean "recorded, no score". They count towards the filter but not towards similarity.
- Some of the 673 books have as few as two scores, so their matches are weak.
- It cannot suggest new or little-known books, and the data stops in 2004.
- It can suggest a book the reader recorded without scoring.

## Other work

"Results saved" means the output is stored in the file. I have not run these again. Where data is marked missing, the notebook needs a file that is not in this repository.

### Machine learning notebooks

| Project | State |
|---|---|
| [Customer segmentation](2.1%20Customer%20Segmentation.ipynb) | K-means with five groups of mall customers. Results saved, data missing. |
| [Wine quality](2.1%20Wine%20Quality%20Prediction.ipynb) | Random forest, 98.4% accuracy. That is no better than always answering "not top quality", which is right for 315 of the 320 test wines. Data missing, available from [UCI](https://archive.ics.uci.edu/dataset/186/wine+quality). |
| [Car prices](2.2%20Car%20Price%20Prediction.ipynb) | Linear regression on 301 cars, mean absolute error 1.22 in the units of the data. Results saved, data missing. |
| [Tweets about the ASUU strike](sentimentanalysis.ipynb) | 92% accuracy, measured against labels made by another tool (VADER), not by people. Data missing. The current version is in [its own repository](https://github.com/Ndifreke000/Sentiment-Analysis-of-students-during-ASUU-Strike-in-Nigeria). |
| [Topics in wine reviews](Exploring_Wine_Reviews_through_Topic_Modeling.ipynb) | Ten topics found with LDA. Results saved. Data from [data.world](https://data.world/datafiniti/wine-beer-and-liquor-reviews). |
| [PCA on crabs](PCA_in_Crabs_Dataset.ipynb) | Results saved, except one late chart that stopped with an error. Data missing. |
| [t-SNE on crabs](t_Stochastic_Neighbor_Embedding_%28t_SNE%29.ipynb) | Results saved, data missing. |
| [Locally linear embedding on crabs](Copy_of_Locally_Linear_Embedding.ipynb) | Results saved, data missing. |
| [Yes or no question answering](Boolean%20Question%20Answering.ipynb) | A run of a notebook from [100 Days of NLP](https://github.com/graviraja/100-Days-of-NLP), not my own design. 72.2% accuracy after three rounds. |
| [Cats and dogs](Cats_and_Dogs_Image_Classification.ipynb) | freeCodeCamp exercise. Unfinished: training stopped in the first round, so there is no score. |
| [Spam text messages](TextClassification.ipynb) | freeCodeCamp exercise. Not built: only the starting template is here. |

### SQL, Power BI and statistics

| Project | State |
|---|---|
| [COVID data exploration](COVID%20Portfolio%20Project%20-%20Data%20Exploration.sql) | SQL Server queries copied from [Alex The Analyst's guided project](https://github.com/AlexTheAnalyst/PortfolioProjects). Kept as study material. |
| [HR dashboard](PowerBI%20remove%20workers.pbix) | An older copy of the file in [hr-performance-powerbi](https://github.com/Ndifreke000/hr-performance-powerbi), which explains it. |
| [Statistical Analysis](Statistical%20Analysis) | A university lab in R with its data files. The script uses a folder path from one computer, so change `setwd` before running it. |
| Probability assignment (the `matpmd4` Python file) | Markov chains and random walks. Exported from Colab, so it holds notebook commands and does not run as plain Python. |

### Maths exercises

[Foundational Math 1](Foundational_Math_1_%28Learn%29.ipynb), [solve for x](Week_02_code_to_solve_for_x.ipynb), [practice questions](Week_02_practice.ipynb) and [extra problems](Week_02_xtra_problems.ipynb), from freeCodeCamp's Colab lessons.
