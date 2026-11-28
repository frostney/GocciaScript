export abstract class Shape {
  abstract area(): number;
  describe(): string {
    return "area " + this.area();
  }
}

export default abstract class Base {
  abstract name: string;
  static label(): string {
    return "abstract default class";
  }
}

export const localDefaultName = Base.name;
