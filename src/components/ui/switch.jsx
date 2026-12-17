import React from "react";

export function Switch({ checked = false, onCheckedChange, id, className = "", ...rest }) {
  return (
    <button
      type="button"
      role="switch"
      aria-checked={!!checked}
      id={id}
      onClick={() => onCheckedChange && onCheckedChange(!checked)}
      className={
        "relative inline-flex h-5 w-9 shrink-0 cursor-pointer rounded-full border border-slate-600 transition-colors " +
        (checked ? "bg-rose-600" : "bg-slate-700") +
        " " +
        className
      }
      {...rest}
    >
      <span
        className={
          "pointer-events-none absolute top-0.5 left-0.5 block h-3.5 w-3.5 rounded-full bg-white shadow transition-transform " +
          (checked ? "translate-x-4" : "translate-x-0")
        }
      />
    </button>
  );
}
