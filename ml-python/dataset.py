import numpy as np

CLASSES = ["stable", "speeding-up", "slowing-down", "uneven"]
N_CHUNKS = 8 #a session is split into 8 parts
N_FEAUTERS = 2 * N_CHUNKS #16 inputs
MIN_NOTES = 17 #at least to gaps in every part

#real and artificial sessions
def gaps_from_times(times):
    gaps = np.diff(np.asarray(times, dtype=float))
    return gaps[gaps>0]

def normalize_gaps(gaps):
    return gaps/np.median(gaps)

def chunk_means(gaps):
    return [chunk.mean() for chunk in np.array_split(gaps, N_CHUNKS)]

def chunk_spreads(gaps):
    return [chunk.std() for chunk in np.array_split(graps, N_CHUNKS)]

def session_feauters (played):
    gaps = normalize_gaps(gaps_from_times(played))
    gaps = np.clip(gaps, 0, 3)
    return np.array(chunk_means(gaps) + chunk_spreads(gaps))





