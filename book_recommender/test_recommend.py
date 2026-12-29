"""Checks on a tiny invented ratings table. No download is needed."""
import unittest

import pandas as pd

from recommend import build_matrix, filter_ratings, find_titles, hit_rate, recommend

BOOKS = pd.DataFrame({'isbn': list('abcdef'), 'author': 'Invented',
                      'title': ['Red Dragon Rising', 'Red Dragon Falling', 'Quiet Garden',
                                'Loud Garden', 'Rare Book', 'Red Dragon Rising']})
# Readers 1 to 3 like the dragon books, 4 to 6 the garden books. A zero is "no score given".
ROWS = [(1, 'a', 9), (1, 'b', 8), (2, 'a', 8), (2, 'b', 9), (3, 'a', 10), (3, 'b', 9), (3, 'c', 0),
        (4, 'c', 9), (4, 'd', 8), (5, 'c', 8), (5, 'd', 9), (6, 'c', 9), (6, 'd', 9), (6, 'a', 1),
        (7, 'e', 10)]
RATINGS = pd.DataFrame(ROWS, columns=['user', 'isbn', 'rating']).astype({'rating': 'float32'})


class RecommenderTest(unittest.TestCase):
    def setUp(self):
        self.data = filter_ratings(RATINGS, BOOKS, min_user=2, min_book=2)
        self.matrix = build_matrix(self.data)
        self.titles = list(self.matrix.index)

    def test_filter_drops_rare_books_and_quiet_readers(self):
        self.assertNotIn('Rare Book', self.titles)
        self.assertNotIn(7, self.matrix.columns)

    def test_two_editions_count_once_per_reader(self):
        extra = pd.DataFrame([(1, 'f', 9), (2, 'f', 8)], columns=RATINGS.columns)
        data = filter_ratings(pd.concat([RATINGS, extra]), BOOKS, min_user=2, min_book=2)
        self.assertFalse(data.duplicated(['title', 'user']).any())

    def test_closest_book_comes_first_and_never_itself(self):
        found = recommend('Red Dragon Rising', self.matrix)
        self.assertEqual(found[0][0], 'Red Dragon Falling')
        self.assertNotIn('Red Dragon Rising', [t for t, _ in found])
        self.assertEqual(recommend('Quiet Garden', self.matrix, n=1)[0][0], 'Loud Garden')

    def test_zero_is_not_a_link_between_books(self):
        # Reader 3 is the only one with both, and gave Quiet Garden no score.
        self.assertNotIn('Quiet Garden', [t for t, _ in recommend('Red Dragon Falling', self.matrix)])

    def test_unknown_book_raises(self):
        with self.assertRaises(KeyError):
            recommend('No Such Book', self.matrix)

    def test_title_lookup(self):
        self.assertEqual(find_titles('  quiet  GARDEN ', self.titles), ('Quiet Garden', []))
        self.assertEqual(find_titles('falling', self.titles), ('Red Dragon Falling', []))
        self.assertEqual(find_titles('red dragon', self.titles),
                         (None, ['Red Dragon Falling', 'Red Dragon Rising']))
        self.assertEqual(find_titles('Quite Gardn', self.titles)[1][0], 'Quiet Garden')
        self.assertEqual(find_titles('zzzzzz', self.titles), (None, []))
        self.assertEqual(find_titles('  ', self.titles), (None, []))

    def test_hidden_book_check(self):
        # Ten readers score only books 0 to 4, ten others only books 5 to 9.
        data = pd.DataFrame([(u, f'Book {b}', 8.0) for u in range(20)
                             for b in range(5 * (u % 2), 5 * (u % 2) + 5)],
                            columns=['user', 'title', 'rating'])
        readers, knn, popular = hit_rate(data, k=1)
        self.assertEqual(readers, 20)
        self.assertEqual(knn, 1.0)
        self.assertLess(popular, 1.0)


if __name__ == '__main__':
    unittest.main()
