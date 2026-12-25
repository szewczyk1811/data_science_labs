import torch
import pytest

class CustomSplitLayer(torch.nn.Module):
    def __init__(self, in_features, out_features, K):
        super().__init__()
        assert in_features % K == 0, "Wymiar wejścia musi być podzielny przez K"
        assert out_features % K == 0, "Wymiar wyjścia musi być podzielny przez K"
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

def test_wymiary_wyjsciowe():
    batch_size = 5
    layer = CustomSplitLayer(in_features=12, out_features=8, K=4)
    x = torch.randn(batch_size, 12)
    out = layer(x)
    assert out.shape == (batch_size, 8), f"Oczekiwano (5, 8), otrzymano {out.shape}"

def test_zabezpieczenia_dzielenia():
    with pytest.raises(AssertionError):
        CustomSplitLayer(in_features=10, out_features=8, K=4)

def test_matematyki():
    layer = CustomSplitLayer(in_features=4, out_features=4, K=2)
    # chunk_in = 2, chunk_out = 2
    # Wagi mają wymiar (2, 2)

    with torch.no_grad():
        layer.weight.fill_(1.0)
        layer.bias.fill_(0.0)

    x = torch.tensor([[1.0, 2.0, 3.0, 4.0]])
    expected_out = torch.tensor([[3.0, 3.0, 7.0, 7.0]])
    out = layer(x)

    assert torch.allclose(out, expected_out), f"Błąd w mnożeniu macierzy. Otrzymano: {out}"

if __name__ == "__main__":
    test_wymiary_wyjsciowe()
    test_zabezpieczenia_dzielenia()
    test_matematyki()

#python3 UczenieMaszynoweLista2Zad3.py