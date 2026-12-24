"use client";

import { run } from "gocciascript";
import { useEffect } from "react";

export default function Page() {
  useEffect(() => {
    globalThis.goccia = run;
  }, []);
  return <p>gocciascript with Next.js</p>;
}
