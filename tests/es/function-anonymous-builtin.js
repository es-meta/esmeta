var f = Function.prototype;
var t = Object.getOwnPropertyDescriptor(f, "caller").get;
var s1 = String(f);
var s2 = String(t);
