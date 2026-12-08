import { describe, expect, it } from "vitest";
import { dealerSeat, dealOrder, overhandPackets } from "./DealerDeck";

describe("dealer presentation", () => {
  it("seats the dealer so the first bidder is on their right", () => {
    // view seats run counter-clockwise: 0 us, 1 right, 2 top, 3 left
    expect(dealerSeat(0)).toBe(3);
    expect(dealerSeat(1)).toBe(0);
    expect(dealerSeat(2)).toBe(1);
    expect(dealerSeat(3)).toBe(2);
  });

  it("sends packets round from the first bidder, ending with the dealer", () => {
    expect(dealOrder(2)).toEqual([2, 3, 0, 1]);
    expect(dealOrder(1).at(-1)).toBe(dealerSeat(1));
  });

  it("lifts small overhand packets that account for every card", () => {
    for (const draw of [0, 0.5, 0.999]) {
      const packets = overhandPackets(32, () => draw);
      expect(packets.reduce((sum, size) => sum + size, 0)).toBe(32);
      expect(Math.max(...packets)).toBeLessThanOrEqual(6);
      expect(Math.min(...packets.slice(0, -1))).toBeGreaterThanOrEqual(3);
    }
  });
});
