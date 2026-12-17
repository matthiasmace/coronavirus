import React from "react";

export function Card({ className = "", children, ...rest }) {
  return (
    <div className={"rounded-xl border border-slate-800 bg-slate-900 text-slate-100 " + className} {...rest}>
      {children}
    </div>
  );
}

export function CardContent({ className = "", children, ...rest }) {
  return (
    <div className={"p-4 " + className} {...rest}>{children}</div>
  );
}
