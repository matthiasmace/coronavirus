import React from "react";

export function Badge({ variant = "default", className = "", children, ...rest }) {
  return (
    <span
      className={
        "inline-flex items-center rounded-md border border-transparent px-2 py-0.5 text-[11px] font-medium " + className
      }
      {...rest}
    >
      {children}
    </span>
  );
}
