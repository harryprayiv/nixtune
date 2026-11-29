//! The two ways the level moves: a fade along a curve, and a weight on a
//! spring that follows a hand.
//!
//! Both work in the units the level is written in (scale.rs): the card's
//! own decibel steps where it has them, whole percent otherwise. A fade
//! is therefore even to the ear when its curve is linear.

/// A fade's curve: an order n from 1 (linear) to 5 (quintic) and a pivot
/// p from 0 to 1, the point along the fade where easing in turns into
/// easing out. Before the pivot the curve is p*(x/p)^n, after it
/// 1 - (1-p)*((1-x)/(1-p))^n. A pivot of 1 eases in, 0 eases out, a half
/// is the in-out curve. Every curve rises from 0 to 1 and never passes
/// either end, so a fade never overshoots the level it is going to.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Curve {
    pub order: u8,
    pub pivot: f64,
}

impl Curve {
    pub const PLAIN: Curve = Curve {
        order: 3,
        pivot: 0.5,
    };

    /// From the page's numbers: order 1 to 5, pivot 0 to 100.
    pub fn from_settings(order: u8, pivot: u8) -> Curve {
        Curve {
            order: order.clamp(1, 5),
            pivot: f64::from(pivot.min(100)) / 100.0,
        }
    }

    /// How far along the change the level is at a fraction x of the time.
    pub fn at(self, x: f64) -> f64 {
        let n = i32::from(self.order);
        let p = self.pivot;
        if x <= 0.0 {
            0.0
        } else if x >= 1.0 {
            1.0
        } else if p <= 0.0 {
            1.0 - (1.0 - x).powi(n)
        } else if p >= 1.0 {
            x.powi(n)
        } else if x < p {
            p * (x / p).powi(n)
        } else {
            1.0 - (1.0 - p) * ((1.0 - x) / (1.0 - p)).powi(n)
        }
    }
}

/// A fade under way: from one level to another over a time, along a
/// curve, started at a moment on the deck's clock (milliseconds).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Fade {
    pub from: f64,
    pub to: f64,
    pub start: u64,
    pub length: u64,
    pub curve: Curve,
}

impl Fade {
    pub fn at(&self, now: u64) -> f64 {
        let x = if self.length == 0 {
            1.0
        } else {
            now.saturating_sub(self.start) as f64 / self.length as f64
        };
        self.from + (self.to - self.from) * self.curve.at(x)
    }

    pub fn done(&self, now: u64) -> bool {
        now.saturating_sub(self.start) >= self.length
    }
}

/// How the weight that follows a hand behaves, in units per second.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Spring {
    /// Stiffness in radians a second. The level covers 95% of a move in
    /// about 4.74 / w seconds.
    pub w: f64,
    /// The fastest the level may climb.
    pub up: f64,
    /// The fastest the level may fall.
    pub down: f64,
}

impl Spring {
    /// The stiffness for a damper time: the time the weight takes to
    /// cover 95% of a move.
    pub fn stiffness(damper_ms: u64) -> f64 {
        4.74 / (damper_ms.max(200) as f64 / 1000.0)
    }

    /// One step of a critically damped spring toward goal, under the
    /// speed limits. Gathering speed is held to reaching the limit in
    /// half a second; slowing down is not held at all, so the weight can
    /// always stop where it is going. Returns the new position and speed,
    /// and whether it has arrived.
    pub fn step(self, pos: f64, vel: f64, goal: f64, dt: f64) -> (f64, f64, bool) {
        let d = goal - pos;
        let mut acc = self.w * self.w * d - 2.0 * self.w * vel;
        if acc > 0.0 && vel >= 0.0 && acc > 2.0 * self.up {
            acc = 2.0 * self.up;
        }
        if acc < 0.0 && vel <= 0.0 && acc < -2.0 * self.down {
            acc = -2.0 * self.down;
        }
        let vel = (vel + acc * dt).clamp(-self.down, self.up);
        let next = pos + vel * dt;
        let passed = (d > 0.0 && next > goal) || (d < 0.0 && next < goal);
        if passed || ((goal - next).abs() < 0.3 && vel.abs() < 1.0) {
            (goal, 0.0, true)
        } else {
            (next, vel, false)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_curve_starts_at_zero_and_ends_at_one() {
        for order in 1..=5 {
            for pivot in [0, 1, 25, 50, 75, 99, 100] {
                let c = Curve::from_settings(order, pivot);
                assert_eq!(c.at(0.0), 0.0);
                assert_eq!(c.at(1.0), 1.0);
            }
        }
    }

    #[test]
    fn every_curve_only_rises_and_stays_in_range() {
        for order in 1..=5 {
            for pivot in 0..=100u8 {
                let c = Curve::from_settings(order, pivot);
                let mut last = 0.0;
                for i in 0..=1000 {
                    let y = c.at(f64::from(i) / 1000.0);
                    assert!(
                        (0.0..=1.0).contains(&y),
                        "order {order} pivot {pivot} x {i}: {y}"
                    );
                    assert!(
                        y + 1e-12 >= last,
                        "order {order} pivot {pivot} falls at {i}"
                    );
                    last = y;
                }
            }
        }
    }

    #[test]
    fn the_curve_is_continuous_at_the_pivot() {
        for order in 1..=5 {
            for pivot in 1..100u8 {
                let c = Curve::from_settings(order, pivot);
                let p = c.pivot;
                let below = c.at(p - 1e-9);
                let above = c.at(p + 1e-9);
                assert!((below - above).abs() < 1e-6);
                assert!((c.at(p) - p).abs() < 1e-12);
            }
        }
    }

    #[test]
    fn a_fade_reaches_its_end_exactly() {
        let f = Fade {
            from: 200.0,
            to: 104.0,
            start: 1000,
            length: 320,
            curve: Curve::PLAIN,
        };
        assert_eq!(f.at(1000), 200.0);
        assert_eq!(f.at(1320), 104.0);
        assert_eq!(f.at(5000), 104.0);
        assert!(f.done(1320));
        assert!(!f.done(1319));
    }

    #[test]
    fn the_spring_arrives_without_overshooting() {
        let s = Spring {
            w: Spring::stiffness(1354),
            up: 48.0,
            down: 120.0,
        };
        for (from, to) in [(0.0, 200.0), (200.0, 10.0), (100.0, 101.0), (150.0, 149.0)] {
            let (mut pos, mut vel) = (from, 0.0);
            let mut arrived = false;
            for _ in 0..2000 {
                let (p, v, a) = s.step(pos, vel, to, 0.01);
                if to > from {
                    assert!(p <= to && p + 1e-9 >= pos);
                } else {
                    assert!(p >= to && p <= pos + 1e-9);
                }
                pos = p;
                vel = v;
                if a {
                    arrived = true;
                    break;
                }
            }
            assert!(arrived, "{from} to {to} never arrived");
            assert_eq!(pos, to);
        }
    }

    #[test]
    fn the_spring_respects_its_speed_limits() {
        let s = Spring {
            w: 50.0,
            up: 48.0,
            down: 120.0,
        };
        let (mut pos, mut vel) = (0.0, 0.0);
        for _ in 0..500 {
            let (p, v, _) = s.step(pos, vel, 240.0, 0.01);
            assert!(v <= 48.0 + 1e-9);
            assert!(p - pos <= 0.48 + 1e-9);
            pos = p;
            vel = v;
        }
    }
}