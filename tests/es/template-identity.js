function tag(strings) { return strings; }
function id(x) { return x; }
function direct() { return tag`a${1}b`; }
function wrapped() { return (tag`a${1}b`); }
function argument() { return id(tag`a${1}b`); }
function arrow() { return (x => tag`a${1}b`)(); }

var sameDirect = direct() === direct();
var sameWrapped = wrapped() === wrapped();
var sameArgument = argument() === argument();
var sameArrow = arrow() === arrow();
var distinctSites = (tag`a${1}b`) !== (tag`a${1}b`);
var source = "(tag`a${1}b`)";
var distinctParses = eval(source) !== eval(source);
