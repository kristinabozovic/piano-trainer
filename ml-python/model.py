from pathlib import Path
import torch
import torch.nn as nn

from dataset import CLASSES, N_FEATURES, make_synthetic_dataset, real_dataset
from export_dataset import load_edn_sessions

BASE_DIR = Path(__file__).resolve().parent
EDN_FILE = BASE_DIR.parent / "dataset.edn"
WEIGHTS_FILE = BASE_DIR.parent / "weights.edn"
N_HIDDEN = 32

class RhythmNet(nn.Module):
    def __init__(self):
        super().__init__()
        self.layer1 = nn.Linear(N_FEATURES, N_HIDDEN)
        self.layer2 = nn.Linear(N_HIDDEN, N_HIDDEN)
        self.layer3 = nn.Linear(N_HIDDEN, len(CLASSES))

    def forward(self,x):
        x = torch.relu(self.layer1(x))
        x = torch.relu(self.layer2(x))
        return self.layer3(x)


def to_tensors(features, labels):
    return torch.tensor(features), torch.tensor(labels, dtype=torch.long)


def train_model(model, features, labels, epochs=200, learning_rate=0.01):
    x,y = to_tensors(features, labels)
    loss_function = nn.CrossEntropyLoss()
    optimizer = torch.optim.Adam(model.parameters(), lr=learning_rate)
    for epoch in range(1, epochs+1):
        optimizer.zero_grad()
        loss = loss_function(model(x), y)
        loss.backward()
        optimizer.step()
        if epoch % 20 == 0:
            print(f"Epoch {epoch:3d} | Loss: {loss.item():.4f}")


def predict(model, features):
    with torch.no_grad():
        outputs = model(torch.tensor(features))
    return outputs.argmax(dim=1).numpy()


def accuracy(model, features, labels):
    return float((predict(model, features) == labels).mean())


def check_real_sessions(model):
    sessions = load_edn_sessions(EDN_FILE)
    features, labels, usable = real_dataset(sessions)
    print(f"\nReal sessions with a label: {len(usable)}")
    if len(usable)==0:
        return
    guesses = predict(model, features)
    for session, guess in zip(usable, guesses):
        print(f" #{session['session_index']:02d} | real: {session['label']:13} | network: {CLASSES[guess]}")
    print(f"Accuracy on real sessions: {accuracy(model, features, labels):.2f}")

def numbers_to_edn(numbers):
    return "[" + " ".join(f"{float(n):.6f}" for n in numbers) + "]"


def layer_to_edn(layer):
    weights = layer.weight.detach().numpy()
    bias = layer.bias.detach().numpy()
    rows, cols = weights.shape
    return (f"{{:rows {rows} :cols {cols}\n"
            f"  :weights {numbers_to_edn(weights.flatten())}\n"
            f"  :bias {numbers_to_edn(bias)}}}")


def save_weights_to_edn(model, path):
    classes = " ".join(f'"{c}"' for c in CLASSES)
    text = (f"{{:classes [{classes}]\n"
            f" :layer-1 {layer_to_edn(model.layer1)}\n"
            f" :layer-2 {layer_to_edn(model.layer2)}\n"
            f" :layer-3 {layer_to_edn(model.layer3)}}}\n")
    path.write_text(text, encoding="utf-8")
    print(f"\nWeights saved: {path}")


if __name__ == "__main__":
    torch.manual_seed(0)
    x_train, y_train = make_synthetic_dataset(4000, seed=0)
    x_test, y_test = make_synthetic_dataset(1000, seed=1)

    model = RhythmNet()
    train_model(model, x_train, y_train)
    print(f"\nAccuracy on synthetic dataset: {accuracy(model, x_test, y_test):.2f}")

    check_real_sessions(model)
    save_weights_to_edn(model, WEIGHTS_FILE)

#python ml-python/model.py













