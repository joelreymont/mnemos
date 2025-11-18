"""Test fixture: Multi-language project - Python file"""

def factorial(n):
    """Calculate factorial of n."""
    if n <= 1:
        return 1
    return n * factorial(n - 1)

class Calculator:
    """Simple calculator class."""

    def __init__(self):
        self.result = 0

    def add(self, x):
        """Add x to result."""
        self.result += x
        return self.result

    def multiply(self, x):
        """Multiply result by x."""
        self.result *= x
        return self.result

    def reset(self):
        """Reset result to 0."""
        self.result = 0

if __name__ == "__main__":
    print(f"5! = {factorial(5)}")
