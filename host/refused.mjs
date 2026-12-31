// What a person can do something about, told without a stack.
export class Refused extends Error {}
export const refuse = (says) => { throw new Refused(says); };
