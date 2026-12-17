import React, { createContext, useContext } from "react";

const TabsCtx = createContext(null);

export function Tabs({ value, onValueChange, className = "", children, ...rest }) {
  return (
    <TabsCtx.Provider value={{ value, onValueChange }}>
      <div className={className} {...rest}>{children}</div>
    </TabsCtx.Provider>
  );
}

export function TabsList({ className = "", children, ...rest }) {
  return (
    <div className={"flex flex-wrap gap-1 " + className} {...rest}>{children}</div>
  );
}

export function TabsTrigger({ value, className = "", children, ...rest }) {
  const ctx = useContext(TabsCtx);
  const active = ctx && ctx.value === value;
  return (
    <button
      type="button"
      onClick={() => ctx && ctx.onValueChange && ctx.onValueChange(value)}
      className={
        (active
          ? "bg-rose-600 text-white border-rose-600 "
          : "bg-slate-900 text-slate-300 border-slate-700 hover:bg-slate-800 ") +
        "inline-flex items-center justify-center whitespace-nowrap rounded-md border px-2.5 py-1 text-xs font-medium transition-colors cursor-pointer " +
        className
      }
      {...rest}
    >
      {children}
    </button>
  );
}

export function TabsContent({ value, className = "", children, ...rest }) {
  const ctx = useContext(TabsCtx);
  if (!ctx || ctx.value !== value) return null;
  return (
    <div className={className} {...rest}>{children}</div>
  );
}
