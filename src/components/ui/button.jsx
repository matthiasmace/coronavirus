import React from "react";

export function Button({ variant = "default", size = "default", className = "", children, ...rest }) {
  const base =
    "inline-flex items-center justify-center gap-1 rounded-md font-medium transition-colors disabled:opacity-50 disabled:pointer-events-none cursor-pointer ";
  const v =
    variant === "outline"
      ? "border border-slate-700 bg-slate-900 text-slate-300 hover:bg-slate-800 "
      : "bg-rose-600 text-white hover:bg-rose-500 ";
  const s = size === "sm" ? "h-7 px-2.5 text-xs " : "h-9 px-3 text-sm ";
  return (
    <button type="button" className={base + v + s + className} {...rest}>
      {children}
    </button>
  );
}
