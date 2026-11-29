export const get = object => key => () => object[key] ?? null;
export const set = object => key => value => () => { object[key] = value; };
export const missingText = null;
