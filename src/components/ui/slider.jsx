import React from "react";

export function Slider({ value = [0], onValueChange, min = 0, max = 100, step = 1, className = "", ...rest }) {
  const v = Array.isArray(value) ? value[0] : value;
  return (
    <input
      type="range"
      value={v}
      min={min}
      max={max}
      step={step}
      onChange={(e) => onValueChange && onValueChange([Number(e.target.value)])}
      className={"w-full cursor-pointer accent-rose-600 " + className}
      {...rest}
    />
  );
}
