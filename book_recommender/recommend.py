"""Suggest books that the same readers scored in a similar way.

    python recommend.py "The Da Vinci Code"
    python recommend.py --evaluate
"""
import argparse
import difflib
import html
import shutil
import sys
import urllib.request
import zipfile
from pathlib import Path

import numpy as np
import pandas as pd

DATA_URL = 'https://cdn.freecodecamp.org/project-data/books/book-crossings.zip'
DATA_FILE = Path(__file__).parent / 'data' / 'book-crossings.zip'


def load(path=DATA_FILE):
    """Return (ratings, books), downloading the 26 MB file the first time."""
    path = Path(path)
    if not path.exists():
        print(f'Downloading {DATA_URL}', file=sys.stderr)
        path.parent.mkdir(parents=True, exist_ok=True)
        part = path.with_suffix('.part')
        # The server refuses Python's default client name, so the script gives its own.
        request = urllib.request.Request(DATA_URL, headers={'User-Agent': 'book-recommender-script'})
        with urllib.request.urlopen(request, timeout=60) as response, open(part, 'wb') as f:
            shutil.copyfileobj(response, f)
        part.replace(path)
    options = dict(encoding='ISO-8859-1', sep=';', header=0)
    with zipfile.ZipFile(path) as z:
        # The archive also holds a table about the readers. It is never opened.
        with z.open('BX-Books.csv') as f:
            books = pd.read_csv(f, names=['isbn', 'title', 'author'], dtype=str,
                                usecols=['isbn', 'title', 'author'], **options)
        with z.open('BX-Book-Ratings.csv') as f:
            ratings = pd.read_csv(f, names=['user', 'isbn', 'rating'],
                                  dtype={'user': 'int32', 'isbn': str, 'rating': 'float32'}, **options)
    books['title'] = books['title'].map(html.unescape, na_action='ignore')
    return ratings, books


def filter_ratings(ratings, books, min_user=200, min_book=100):
    """Keep busy readers and well-known books. Both limits count every row, zeros included."""
    users = ratings['user'].value_counts().loc[lambda s: s >= min_user].index
    isbns = ratings['isbn'].value_counts().loc[lambda s: s >= min_book].index
    kept = ratings[ratings['user'].isin(users) & ratings['isbn'].isin(isbns)]
    return kept.merge(books, on='isbn').drop_duplicates(['title', 'user'])


def build_matrix(data):
    """One row per book, one column per reader. A zero means the reader gave no score."""
    return data.pivot(index='title', columns='user', values='rating').fillna(0)


def similarity(values):
    """Cosine similarity between every pair of rows. A book never matches itself."""
    unit = values / np.maximum(np.linalg.norm(values, axis=1, keepdims=True), 1e-9)
    sim = unit @ unit.T
    np.fill_diagonal(sim, 0)
    return sim


def find_titles(query, titles, limit=5):
    """Return (exact, options): the one matching title or None, and titles to offer instead."""
    q = ' '.join(query.casefold().split())
    if not q:
        return None, []
    lower = [t.casefold() for t in titles]
    same = [t for t, low in zip(titles, lower) if low == q]
    if same:
        return (query if query in same else same[0]), []
    partial = [t for t, low in zip(titles, lower) if q in low]
    if len(partial) == 1:
        return partial[0], []
    if partial:
        return None, partial[:limit]
    # Compare the query with every run of the same number of words in each title.
    size, scored = len(q.split()), []
    for title, low in zip(titles, lower):
        words = low.split()
        runs = [' '.join(words[i:i + size]) for i in range(max(1, len(words) - size + 1))]
        best = max(difflib.SequenceMatcher(None, q, run).ratio() for run in runs)
        if best >= 0.75:
            scored.append((-best, title))
    return None, [title for _, title in sorted(scored)[:limit]]


def recommend(title, matrix, n=5):
    """Return the n closest books as (title, similarity), closest first."""
    if title not in matrix.index:
        raise KeyError(f'{title!r} is not in the filtered data')
    values = matrix.values
    lengths = np.maximum(np.linalg.norm(values, axis=1), 1e-9)
    row = matrix.index.get_loc(title)
    sim = (values @ values[row]) / (lengths * lengths[row])
    sim[row] = -1
    order = np.argsort(-sim, kind='stable')[:n]
    return [(matrix.index[i], float(sim[i])) for i in order if sim[i] > 0]


def hit_rate(data, seed=42, k=10, liked=7, min_liked=5):
    """Hide one liked book per reader, then look for it in the top k.

    Returns (readers tested, share found by similarity, share found by a most-rated list).
    """
    good = data[data['rating'] >= liked]
    eligible = good['user'].value_counts().loc[lambda s: s >= min_liked].index
    test = good[good['user'].isin(eligible)].groupby('user').sample(1, random_state=seed)
    matrix = build_matrix(data)
    values = matrix.values.copy()
    rows, cols = matrix.index.get_indexer(test['title']), matrix.columns.get_indexer(test['user'])
    values[rows, cols] = 0
    sim, popularity = similarity(values), (values > 0).sum(axis=1)
    hits = np.zeros(2)
    for row, col in zip(rows, cols):
        scores = values[:, col]
        for i, ranking in enumerate((sim @ scores, popularity)):
            hits[i] += row in np.argsort(-np.where(scores > 0, -1, ranking), kind='stable')[:k]
    return len(test), *(hits / max(len(test), 1)).tolist()


def main(argv=None):
    parser = argparse.ArgumentParser(description='Suggest books from what similar readers liked.')
    parser.add_argument('title', nargs='?', help='a book title, or part of one')
    parser.add_argument('-n', type=int, default=5, help='how many books to suggest (default 5)')
    parser.add_argument('--evaluate', action='store_true', help='run the hidden-book check over 20 draws')
    parser.add_argument('--data', default=DATA_FILE, help='path to book-crossings.zip')
    args = parser.parse_args(argv)
    if not args.evaluate and not args.title:
        parser.error('give a book title, or --evaluate')
    data = filter_ratings(*load(args.data))

    if args.evaluate:
        print(f'{len(data):,} rows, {(data.rating > 0).sum():,} with a score, '
              f'{data.title.nunique()} books, {data.user.nunique()} readers')
        runs = np.array([hit_rate(data, seed) for seed in range(20)])
        for name, col in (('Nearest neighbours', 1), ('Most-rated list', 2)):
            print(f'{name}: hidden book in top 10 for {runs[:, col].mean():.1%} on average '
                  f'({runs[:, col].min():.1%} to {runs[:, col].max():.1%} over 20 draws)')
        return 0

    matrix = build_matrix(data)
    title, options = find_titles(args.title, list(matrix.index))
    if title is None:
        print(f'No single match for "{args.title}" among the {len(matrix)} books with enough ratings.')
        if options:
            print('Did you mean:\n' + '\n'.join(f'  {t}' for t in options))
        return 1
    print(f'Readers who scored "{title}" also scored:')
    for other, sim in recommend(title, matrix, args.n):
        print(f'  {sim:.2f}  {other}')
    return 0


if __name__ == '__main__':
    sys.exit(main())
