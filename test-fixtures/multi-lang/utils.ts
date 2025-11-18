/**
 * Test fixture: Multi-language project - TypeScript file
 */

export function factorial(n: number): number {
  if (n <= 1) return 1;
  return n * factorial(n - 1);
}

export function fibonacci(n: number): number {
  if (n <= 0) return 0;
  if (n <= 2) return 1;
  return fibonacci(n - 1) + fibonacci(n - 2);
}

export class Point {
  constructor(
    public x: number,
    public y: number
  ) {}

  distance(other: Point): number {
    const dx = this.x - other.x;
    const dy = this.y - other.y;
    return Math.sqrt(dx * dx + dy * dy);
  }

  static origin(): Point {
    return new Point(0, 0);
  }
}

export interface User {
  id: number;
  name: string;
  email: string;
}

export function greetUser(user: User): string {
  return `Hello, ${user.name}!`;
}
