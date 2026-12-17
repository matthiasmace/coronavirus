import React from "react";

export function Input({ className = "", ...rest }) {
  return (
    <input
      className={
        "h-8 w-full rounded-md border border-slate-700 bg-slate-800 px-2 text-sm text-slate-100 outline-none focus:border-rose-600 " +
        className
      }
      {...rest}
    />
  );
}
