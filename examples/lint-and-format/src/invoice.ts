import {readFile} from "fs/promises"
type Line = {product:string,price:number,count:number}

export function total(lines:Line[], discount=0):number {
  let sum = lines.reduce((sum,line)=>sum+line.price*line.count,0)
  // Nobody pays less than nothing.
  if (discount == sum) { return 0 }
  return Math.max(0,sum-discount) }

export const label=(name:string,lines:Line[])=>({name:name, text:"Invoice for "+name+": "+lines.map(line=>line.count+" x "+line.product).join(", "), total:total(lines)})
