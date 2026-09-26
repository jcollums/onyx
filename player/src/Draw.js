"use strict";

// module Draw

exports.getWindowDims = function(){
  return {width: window.innerWidth, height: window.innerHeight};
}

exports.isNarrowScreen = function(){
  return window.matchMedia('(max-width: 700px)').matches;
}

exports.numMod = function(x) {
  return function(y) {
    return x % y;
  };
};
