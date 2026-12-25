#!/usr/bin/env python3

import numpy as np
import pytest
from sklearn.linear_model import LinearRegression

class LinearRegr:
    def fit(self, X, Y):
        n, m = X.shape
        jedynki = np.ones((n, 1))
        X2 = np.hstack((jedynki, X))
        self.theta = np.linalg.inv(X2.T @ X2) @ X2.T @ Y
        return self
    
    def predict(self, X):
        k, m = X.shape
        jedynki = np.ones((k, 1))
        X2 = np.hstack((jedynki, X))
        return X2 @ self.theta


def test_RegressionInOneDim():
    X = np.array([1,3,2,5]).reshape((4,1))
    Y = np.array([2,5, 3, 8])
    a = np.array([1,2,10]).reshape((3,1))
    expected = LinearRegression().fit(X, Y).predict(a)
    actual = LinearRegr().fit(X, Y).predict(a)
    assert list(actual) == pytest.approx(list(expected))

def test_RegressionInThreeDim():
    X = np.array([1,2,3,5,4,5,4,3,3,3,2,5]).reshape((4,3))
    Y = np.array([2,5, 3, 8])
    a = np.array([1,0,0, 0,1,0, 0,0,1, 2,5,7, -2,0,3]).reshape((5,3))
    expected = LinearRegression().fit(X, Y).predict(a)
    actual = LinearRegr().fit(X, Y).predict(a)
    assert list(actual) == pytest.approx(list(expected))


from sklearn.linear_model import Ridge

class RidgeRegr:
    def __init__(self, alpha = 0.0):
        self.alpha = alpha

    def fit(self, X, Y):
        n, m = X.shape
        jedynki = np.ones((n, 1))
        X2 = np.hstack((jedynki, X))
        self.theta = np.zeros((m+1))
        lr = 0.01
        
        for _ in range(20000):
            theta_reg = self.theta.copy()
            theta_reg[0] = 0.0
            grad = X2.T @ (X2 @ self.theta - Y) + self.alpha * theta_reg
            self.theta = self.theta - lr * grad
        return self
    
    def predict(self, X):
        k, m = X.shape
        jedynki = np.ones((k, 1))
        X2 = np.hstack((jedynki, X))
        return X2 @ self.theta


def test_RidgeRegressionInOneDim():
    X = np.array([1,3,2,5]).reshape((4,1))
    Y = np.array([2,5, 3, 8])
    X_test = np.array([1,2,10]).reshape((3,1))
    alpha = 0.3
    expected = Ridge(alpha).fit(X, Y).predict(X_test)
    actual = RidgeRegr(alpha).fit(X, Y).predict(X_test)
    assert list(actual) == pytest.approx(list(expected), rel=1e-5)

def test_RidgeRegressionInThreeDim():
    X = np.array([1,2,3,5,4,5,4,3,3,3,2,5]).reshape((4,3))
    Y = np.array([2,5, 3, 8])
    X_test = np.array([1,0,0, 0,1,0, 0,0,1, 2,5,7, -2,0,3]).reshape((5,3))
    alpha = 0.4
    expected = Ridge(alpha).fit(X, Y).predict(X_test)
    actual = RidgeRegr(alpha).fit(X, Y).predict(X_test)
    assert list(actual) == pytest.approx(list(expected), rel=1e-3)


import matplotlib.pyplot as plt
import math

class Dual:
    def __init__(self, real, dual):
        self.real = real
        self.dual = dual

    def __add__(self, other):
        return Dual(self.real + other.real, self.dual + other.dual)
    
    def __sub__(self, other):
        return Dual(self.real - other.real, self.dual - other.dual)
    
    def __mul__(self, other):
        return Dual(self.real * other.real, self.dual * other.real + self.real * other.dual)

    def __truediv__(self, other):
        return Dual(self.real / other.real, (self.dual * other.real - self.real * other.dual) / (other.real ** 2))

    def __neg__(self):
        return Dual(-self.real, -self.dual)

def sin(x):
    return Dual(math.sin(x.real), math.cos(x.real) * x.dual)

def cos(x):
    return Dual(math.cos(x.real), -math.sin(x.real) * x.dual)

def exp(x):
    return Dual(math.exp(x.real), math.exp(x.real) * x.dual)

def log(x):
    return Dual(math.log(x.real), (1.0 / x.real) * x.dual)

def f(x):
    return exp(-x) * sin(x)

if __name__ == "__main__":
    x_vals = np.linspace(-10, 10, 400)


    y_vals = []
    dy_vals = []

    for x in x_vals:
        x_dual = Dual(x, dual=1.0)
        result = f(x_dual)
        y_vals.append(result.real)   # f(x)
        dy_vals.append(result.dual)  # f'(x)


    plt.figure(figsize=(10, 5))
    plt.plot(x_vals, y_vals, label=r"$f(x)$", color="blue", linewidth=2)
    plt.plot(x_vals, dy_vals, label=r"$f'(x)$ (Auto-Diff)", color="red", linestyle="--", linewidth=2)

    plt.axhline(0, color="black", linewidth=0.8, linestyle=":")
    plt.axvline(0, color="black", linewidth=0.8, linestyle=":")
    plt.title("Funkcja i jej pochodna", fontsize=14)
    plt.xlabel("x", fontsize=12)
    plt.ylabel("y", fontsize=12)
    plt.grid(True, alpha=0.3)
    plt.legend(fontsize=11)
    plt.tight_layout()
    plt.show()


def test_cos():
    funkcja = lambda x : x * cos(x)
    pochodna = lambda x : cos(x) - x * sin(x)
    x_vals = np.linspace(-10, 10, 400)
    for x in x_vals:
        x_dual = Dual(x, dual=1.0)
        result = funkcja(x_dual)
        expected = pochodna(x_dual)
        assert result.dual == pytest.approx(expected.real, rel=1e-6)

def test_cosx2():
    funkcja = lambda x : x * cos(x * x)
    pochodna = lambda x : cos(x * x) - Dual(2.0, 0.0) * x * x * sin(x * x)
    x_vals = np.linspace(-10, 10, 400)
    for x in x_vals:
        x_dual = Dual(x, dual=1.0)
        result = funkcja(x_dual)
        expected = pochodna(x_dual)
        assert result.dual == pytest.approx(expected.real, rel=1e-6)

def test_dzielenie():
    sigmoid = lambda x : Dual(1.0, 0.0) / (Dual(1.0, 0.0) + exp(-x))
    pochodna = lambda x : sigmoid(x) * (Dual(1.0, 0.0) - sigmoid(x))
    x_vals = np.linspace(-10, 10, 400)
    for x in x_vals:
        x_dual = Dual(x, dual=1.0)
        result = sigmoid(x_dual)
        expected = pochodna(x_dual)
        assert result.dual == pytest.approx(expected.real, rel=1e-6)

def test_wlasnej_funkcji():
    funkcja = lambda x: exp(-x) * sin(x)
    pochodna = lambda x: exp(-x) * (cos(x) - sin(x))
    
    x_vals = np.linspace(-10, 10, 400)
    for x in x_vals:
        x_dual = Dual(x, dual=1.0)
        result = funkcja(x_dual)
        expected = pochodna(x_dual)
        assert result.dual == pytest.approx(expected.real, rel=1e-6)
                        
if __name__ == "__main__":
    pytest.main([__file__])
