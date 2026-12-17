import React from "react";

export function Label({ className = "", children, ...rest }) {
  return (
    <label className={"text-slate-300 " + className} {...rest}>
      {children}
    </label>
  );
}
