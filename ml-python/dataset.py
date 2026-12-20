import numpy as np

CLASSES = ["stable", "speeding-up", "slowing-down", "uneven"]
N_CHUNKS = 8 #a session is split into 8 parts
N_FEATURES = 2 * N_CHUNKS #16 inputs
MIN_NOTES = 17 #at least 2 gaps in every part

#real and synthetic sessions
def gaps_from_times(times):
    gaps = np.diff(np.asarray(times, dtype=float))
    return gaps[gaps>0]

def normalize_gaps(gaps):
    return gaps/np.median(gaps)

def chunk_means(gaps):
    return [chunk.mean() for chunk in np.array_split(gaps, N_CHUNKS)]

def chunk_spreads(gaps):
    return [chunk.std() for chunk in np.array_split(gaps, N_CHUNKS)]

def session_features(played):
    gaps = normalize_gaps(gaps_from_times(played))
    gaps = np.clip(gaps, 0, 3)
    return np.array(chunk_means(gaps) + chunk_spreads(gaps))


#synthetic sessions
def tempo_curve(label, n_gaps, rng):
    change = rng.uniform(0.15, 0.4)
    if label == "speeding-up":
        return np.linspace(1, 1-change, n_gaps)
    if label == "slowing-down":
        return np.linspace(1, 1+change, n_gaps)
    return np.ones(n_gaps)

def jitter_amount(label, rng):
    if label == "uneven":
        return rng.uniform(0.2, 0.4)
    return rng.uniform(0.02, 0.06)

def drop_some_notes(times, rng, change=0.05):
    keep = rng.random(len(times))>change
    keep[0]=True #first note stays
    return times[keep]

def detector_noise(times, rng):
    noise_ms = rng.uniform(10, 35)
    return np.sort(times + rng.normal(0, noise_ms, len(times)))

def synthetic_session(label, rng):
    n_notes = int(rng.integers(MIN_NOTES + 3, 60))
    base_gap = rng.uniform(250,1000)
    curve = tempo_curve(label, n_notes-1, rng)
    noise = rng.normal(0, jitter_amount(label, rng), n_notes-1)
    gaps = np.clip(base_gap * curve * (1+noise), 50, None)
    times = np.concatenate([[0.0], np.cumsum(gaps)])
    return detector_noise(drop_some_notes(times, rng), rng)

def make_synthetic_dataset(n_sessions, seed=0):
    rng = np.random.default_rng(seed)
    features, labels = [], []
    for i in range(n_sessions):
        class_index = i % len(CLASSES)
        played = synthetic_session(CLASSES[class_index], rng)
        features.append(session_features(played))
        labels.append(class_index)
    return np.array(features, dtype=np.float32), np.array(labels)


#real sessions
def usable_session(session):
    return session["label"] in CLASSES and len(session["played"]) >= MIN_NOTES

def real_dataset(sessions):
    usable = [s for s in sessions if usable_session(s)]
    features = [session_features(s["played"]) for s in usable]
    labels = [CLASSES.index(s["label"]) for s in usable]
    return np.array(features, dtype=np.float32), np.array(labels), usable

if __name__ == "__main__":
    print(gaps_from_times([0, 500, 1000, 1600]))
    print(normalize_gaps(np.array([500,500,600])))
    print(np.round(session_features(list(range(0, 10000, 500))), 2))
    x,y=make_synthetic_dataset(8)
    print(x.shape,y)
    for i in range(4):
        print(CLASSES[i], np.round(x[i][:8], 2), "spread:", np.round(x[i][8:].mean(), 2))

#python ml-python/dataset.py