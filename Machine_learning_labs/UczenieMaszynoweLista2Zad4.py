import torch
import torch.nn as nn
import torch.optim as optim
from torchvision import datasets, transforms
from torch.utils.data import DataLoader

transform = transforms.ToTensor()
train_dataset = datasets.MNIST(root='./data', train=True, download=True, transform=transform)
test_dataset = datasets.MNIST(root='./data', train=False, download=True, transform=transform)

train_loader = DataLoader(dataset=train_dataset, batch_size=64, shuffle=True)
test_loader = DataLoader(dataset=test_dataset, batch_size=64, shuffle=False)

class CustomSplitLayer(nn.Module):
    def __init__(self, in_features, out_features, K):
        super().__init__()
        assert in_features % K == 0, "Wymiar wejścia musi być podzielny przez K"
        assert out_features % K == 0, "Wymiar wyjścia musi być podzielny przez K"
        self.K = K
        self.chunk_in = in_features // K
        self.chunk_out = out_features // K
        self.weight = nn.Parameter(torch.randn(self.chunk_out, self.chunk_in))
        self.bias = nn.Parameter(torch.randn(self.chunk_out))

    def forward(self, x):
        batch_size = x.size(0)
        x_split = x.view(batch_size, self.K, self.chunk_in)
        out_split = torch.matmul(x_split, self.weight.t()) + self.bias
        return out_split.view(batch_size, -1)

class Net_Custom(nn.Module):
    def __init__(self):
        super().__init__()
        self.flatten = nn.Flatten()
        self.custom_layer = CustomSplitLayer(in_features=28 * 28, out_features=112, K=28)
        self.relu1 = nn.ReLU()
        self.fc2 = nn.Linear(112, 64)
        self.relu2 = nn.ReLU()
        self.fc3 = nn.Linear(64, 10)

    def forward(self, x):
        x = self.flatten(x)
        x = self.custom_layer(x)
        x = self.relu1(x)
        x = self.fc2(x)
        x = self.relu2(x)
        return self.fc3(x)

def train_and_evaluate(model, name, epochs=3):
    print(f"\nUruchamianie: {name}")
    criterion = nn.CrossEntropyLoss()
    optimizer = optim.Adam(model.parameters(), lr=0.001)

    model.train()
    for epoch in range(epochs):
        for data, targets in train_loader:
            optimizer.zero_grad()
            outputs = model(data)
            loss = criterion(outputs, targets)
            loss.backward()
            optimizer.step()
        print(f"Epoka: {epoch+1}/{epochs} zakończona.")

    model.eval()
    correct, total = 0, 0
    with torch.no_grad():
        for data, targets in test_loader:
            outputs = model(data)
            _, predicted = torch.max(outputs.data, 1)
            total += targets.size(0)
            correct += (predicted == targets).sum().item()

    accuracy = 100 * correct / total
    print(f"Dokładność na zbiorze testowym: {accuracy:.2f}%")

if __name__ == "__main__":
    model_wlasny = Net_Custom()
    train_and_evaluate(model_wlasny, "Sieć z własną warstwą (K=28)")

#python3 UczenieMaszynoweLista2Zad4.py