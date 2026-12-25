import torch

class CustomSplitLayer(torch.nn.Module):
    def __init__(self, in_features, out_features, K):
        super().__init__()
        self.K = K
        self.chunk_in = in_features // K
        self.chunk_out = out_features // K
        self.weight = torch.nn.Parameter(torch.randn(self.chunk_out, self.chunk_in))
        self.bias = torch.nn.Parameter(torch.randn(self.chunk_out))

    def forward(self, x):
        batch_size = x.size(0)
        x_split = x.view(batch_size, self.K, self.chunk_in)
        out_split = torch.matmul(x_split, self.weight.t()) + self.bias
        out = out_split.view(batch_size, -1)
        return out


x = torch.randn(2000, 128)
with torch.no_grad():
    teacher_model = CustomSplitLayer(in_features=128, out_features=64, K=4)
    y = teacher_model(x)
model = CustomSplitLayer(in_features=128, out_features=64, K=4)

criterion = torch.nn.MSELoss(reduction='sum')
optimizer = torch.optim.SGD(model.parameters(), lr=1e-5)

for t in range(2000):
    y_pred = model(x)
    loss = criterion(y_pred, y)
    optimizer.zero_grad()
    if t==1:
         print(f"Krok {t}: strata = {loss.item():.4f}")
    if t==3:
        print(f"Krok {t}: strata = {loss.item():.4f}")
    if t==10:
        print(f"Krok {t}: strata = {loss.item():.4f}")
    if t==50:
        print(f"Krok {t}: strata = {loss.item():.4f}")
    if t % 100 == 99:
        print(f"Krok {t}: strata = {loss.item():.4f}")
    loss.backward()
    optimizer.step()

#python3 UczenieMaszynoweLista2Zad2.py
