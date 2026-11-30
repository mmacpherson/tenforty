use super::*;
use crate::exact_graph::ExactGraphData;
use crate::exact_number::Exact;

type ContextAt<'g> = Context<'g, ExactGraphData>;
type Rows<'g> = &'g [Bracket<Exact, Option<Exact>>];

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Kind {
    True,
    Planning,
}

pub(crate) enum Reply {
    True(Germ<Exact>),
    Planning(Option<Exact>),
}

impl Reply {
    pub(crate) fn germ(self) -> Germ<Exact> {
        match self {
            Self::True(germ) => germ,
            Self::Planning(_) => unreachable!("expected true reply"),
        }
    }

    pub(crate) fn tangent(self) -> Option<Exact> {
        match self {
            Self::Planning(tangent) => tangent,
            Self::True(_) => unreachable!("expected planning reply"),
        }
    }
}

pub(crate) enum Demand {
    Node(NodeId, Kind),
    Probe(NodeId, Exact),
}

pub(crate) enum Step<'g> {
    Await(Demand, Continuation<'g>),
    Done(Reply),
}

#[derive(Clone, Copy)]
struct Child(NodeId, Kind);

enum Finish<'g> {
    True,
    Planning(Germ<Exact>),
    BracketTrue(NodeId, Rows<'g>),
    BracketPlanning(Rows<'g>),
    ExtremumLimits(ExtremumChoice),
    ExtremumTie(ExtremumChoice),
}

#[derive(Clone, Copy)]
enum ExtremumChoice {
    Max(Extremum<true>),
    Min(Extremum<false>),
}

impl ExtremumChoice {
    fn winner(
        self,
        left: &Germ<Exact>,
        right: &Germ<Exact>,
        site: OperationSite<'_>,
    ) -> DirectionResult<Option<NodeId>> {
        match self {
            Self::Max(op) => op.planning_arm(left, right, site),
            Self::Min(op) => op.planning_arm(left, right, site),
        }
    }

    fn tie(
        self,
        left: Option<Exact>,
        right: Option<Exact>,
        site: OperationSite<'_>,
    ) -> DirectionResult<Option<Exact>> {
        match self {
            Self::Max(_) => Extremum::<true>::planning_tie(left, right, site),
            Self::Min(_) => Extremum::<false>::planning_tie(left, right, site),
        }
    }

    fn children(self, kind: Kind) -> [Child; 2] {
        let (left, right) = match self {
            Self::Max(op) => (op.0, op.1),
            Self::Min(op) => (op.0, op.1),
        };
        [Child(left, kind), Child(right, kind)]
    }
}

struct Ordered<'g> {
    children: [Option<Child>; 4],
    replies: Vec<Reply>,
    finish: Finish<'g>,
}

enum State<'g> {
    Ordered(Ordered<'g>),
    TrueGuard(IfPositive),
    TrueSelected(NodeId),
    Legal(IfPositive, Germ<Exact>),
    Guard(IfPositive, Exact, Option<Exact>),
    GuardTangent(IfPositive, Exact, Option<Exact>),
    Probed(Option<Exact>),
    Forward,
}

pub(crate) struct Continuation<'g>(State<'g>);

impl<'g> Step<'g> {
    fn await_node(node: NodeId, kind: Kind, state: State<'g>) -> Self {
        Self::Await(Demand::Node(node, kind), Continuation(state))
    }

    fn planning(tangent: Option<Exact>) -> Self {
        Self::Done(Reply::Planning(tangent))
    }
}

pub(crate) fn start_true<'g>(
    op: &Op<Exact>,
    site: OperationSite<'_>,
    context: ContextAt<'g>,
    source: impl FnOnce() -> DirectionResult<(Exact, Exact)>,
    present: impl FnOnce(NodeId) -> bool,
) -> DirectionResult<Step<'g>> {
    use Kind::True;
    Ok(
        match point_start(
            op,
            Context {
                graph: context.graph,
                status: context.status,
            },
        )? {
            PointStart::Input => {
                let (point, seed) = source()?;
                Step::Done(Reply::True(Germ::affine(point, seed, site)?))
            }
            PointStart::Present(fact) => {
                Step::Done(Reply::True(Germ::constant(presence_value(present(fact)))))
            }
            PointStart::Immediate(value) => Step::Done(Reply::True(Germ::constant(value))),
            PointStart::Unary(arg) => ordered([Child(arg, True)], Finish::True),
            PointStart::Binary(left, right) => {
                ordered([Child(left, True), Child(right, True)], Finish::True)
            }
            PointStart::Forward(child) => Step::await_node(child, True, State::TrueSelected(child)),
            PointStart::Select(selector) => {
                Step::await_node(selector.condition, True, State::TrueGuard(selector))
            }
            PointStart::BracketIncome(child, rows) => {
                ordered([Child(child, True)], Finish::BracketTrue(child, rows))
            }
        },
    )
}

pub(crate) fn start_planning<'g>(
    op: &Op<Exact>,
    context: ContextAt<'g>,
    germ: Germ<Exact>,
    source: impl FnOnce() -> Exact,
) -> DirectionResult<Step<'g>> {
    use Kind::{Planning, True};
    Ok(match op {
        Op::Input | Op::Import { .. } | Op::Fact { .. } => Step::planning(Some(source())),
        Op::Literal { .. } | Op::Floor { .. } | Op::Present { .. } | Op::Unimplemented { .. } => {
            Step::planning(Some(Exact::zero()))
        }
        Op::Neg { arg } => ordered([Child(*arg, Planning)], Finish::Planning(germ)),
        Op::ByStatus { values } => {
            Step::await_node(*values.get(context.status), Planning, State::Forward)
        }
        Op::TaxTableQuantize { arg, .. } => Step::await_node(*arg, Planning, State::Forward),
        Op::IfPositive {
            cond,
            then,
            otherwise,
        } => {
            let selector = IfPositive {
                condition: *cond,
                then: *then,
                otherwise: *otherwise,
            };
            let selected = germ.selected.expect("certified conditional arm");
            Step::await_node(selected, Planning, State::Legal(selector, germ))
        }
        Op::BracketTax { table, income } => {
            let rows = bracket_rows(&context, table)?;
            ordered(
                [Child(*income, True), Child(*income, Planning)],
                Finish::BracketPlanning(rows),
            )
        }
        Op::PhaseOut { agi, .. } => ordered(
            [Child(*agi, True), Child(*agi, Planning)],
            Finish::Planning(germ),
        ),
        Op::Add { left, right }
        | Op::Sub { left, right }
        | Op::Mul { left, right }
        | Op::Div { left, right } => {
            let first = [Child(*left, True), Child(*right, True)];
            let finish = Finish::Planning(germ);
            if left == right && matches!(op, Op::Sub { .. } | Op::Div { .. }) {
                ordered(first, finish)
            } else {
                ordered(
                    [
                        first[0],
                        first[1],
                        Child(*left, Planning),
                        Child(*right, Planning),
                    ],
                    finish,
                )
            }
        }
        Op::Max { left, right } => extremum_limits(ExtremumChoice::Max(Extremum(*left, *right))),
        Op::Min { left, right } => extremum_limits(ExtremumChoice::Min(Extremum(*left, *right))),
    })
}

fn extremum_limits<'g>(choice: ExtremumChoice) -> Step<'g> {
    ordered(choice.children(Kind::True), Finish::ExtremumLimits(choice))
}

fn ordered<const N: usize>(children: [Child; N], finish: Finish<'_>) -> Step<'_> {
    let mut slots = [None; 4];
    for (slot, child) in slots.iter_mut().zip(children) {
        *slot = Some(child);
    }
    let Child(node, kind) = children[0];
    Step::await_node(
        node,
        kind,
        State::Ordered(Ordered {
            children: slots,
            replies: Vec::with_capacity(N),
            finish,
        }),
    )
}

impl<'g> Continuation<'g> {
    pub(crate) fn resume(
        self,
        op: &Op<Exact>,
        site: OperationSite<'_>,
        context: ContextAt<'g>,
        reply: Reply,
    ) -> DirectionResult<Step<'g>> {
        use Kind::{Planning, True};
        Ok(match self.0 {
            State::Ordered(mut state) => {
                state.replies.push(reply);
                match state.children.get(state.replies.len()).copied().flatten() {
                    Some(Child(node, kind)) => Step::await_node(node, kind, State::Ordered(state)),
                    None => return state.finalize(op, site, context),
                }
            }
            State::TrueGuard(selector) => {
                let selected = selector.true_arm(&reply.germ(), site)?;
                Step::await_node(selected, True, State::TrueSelected(selected))
            }
            State::TrueSelected(selected) => {
                Step::Done(Reply::True(reply.germ().through(selected)))
            }
            State::Legal(selector, germ) => {
                let legal = reply.tangent();
                let selected = germ.selected.expect("certified conditional arm");
                match selector.planning_guard(selected) {
                    Some(guard) => {
                        Step::await_node(guard, True, State::Guard(selector, germ.limit, legal))
                    }
                    None => Step::planning(legal),
                }
            }
            State::Guard(selector, limit, legal) => {
                if IfPositive::probe_guard(&reply.germ(), site)? {
                    Step::await_node(
                        selector.condition,
                        Planning,
                        State::GuardTangent(selector, limit, legal),
                    )
                } else {
                    Step::planning(legal)
                }
            }
            State::GuardTangent(selector, limit, legal) => {
                match selector.probe_candidate(reply.tangent(), site)? {
                    Some(candidate) => {
                        Step::Await(Demand::Probe(candidate, limit), Self(State::Probed(legal)))
                    }
                    None => Step::planning(legal),
                }
            }
            State::Probed(legal) => Step::planning(reply.tangent().or(legal)),
            State::Forward => Step::Done(reply),
        })
    }
}

impl<'g> Ordered<'g> {
    fn finalize(
        self,
        op: &Op<Exact>,
        site: OperationSite<'_>,
        context: ContextAt<'g>,
    ) -> DirectionResult<Step<'g>> {
        let mut ready = Ready {
            children: self.children.into_iter(),
            replies: self.replies.into_iter(),
        };
        Ok(match self.finish {
            Finish::True => Step::Done(Reply::True(true_germ(op, site, context, &mut ready)?)),
            Finish::Planning(germ) => {
                Step::planning(planning(op, site, context, &germ, &mut ready)?)
            }
            Finish::BracketTrue(operand, rows) => Step::Done(Reply::True(bracket_true(
                operand,
                ready.next().1.germ(),
                rows,
                site,
            )?)),
            Finish::BracketPlanning(rows) => Step::planning(bracket_planning(
                ready.next().1.germ(),
                ready.next().1.tangent(),
                rows,
                site,
            )?),
            Finish::ExtremumLimits(choice) => {
                let left = ready.next().1.germ();
                let right = ready.next().1.germ();
                match choice.winner(&left, &right, site)? {
                    Some(selected) => Step::await_node(selected, Kind::Planning, State::Forward),
                    None => ordered(choice.children(Kind::Planning), Finish::ExtremumTie(choice)),
                }
            }
            Finish::ExtremumTie(choice) => Step::planning(choice.tie(
                ready.next().1.tangent(),
                ready.next().1.tangent(),
                site,
            )?),
        })
    }
}

struct Ready {
    children: std::array::IntoIter<Option<Child>, 4>,
    replies: std::vec::IntoIter<Reply>,
}

impl Ready {
    fn next(&mut self) -> (Child, Reply) {
        (
            self.children
                .next()
                .flatten()
                .expect("missing proof operand"),
            self.replies.next().expect("missing proof reply"),
        )
    }

    fn take(&mut self, node: NodeId, kind: Kind) -> Reply {
        let (child, reply) = self.next();
        assert!(
            child.0 == node && child.1 == kind,
            "proof demand/operand mismatch"
        );
        reply
    }
}

impl TrueResolver<Exact> for Ready {
    fn germ(&mut self, node: NodeId) -> DirectionResult<Germ<Exact>> {
        Ok(self.take(node, Kind::True).germ())
    }

    fn source(&mut self, _: NodeId) -> DirectionResult<(Exact, Exact)> {
        unreachable!("a ready-only operation cannot demand a source")
    }

    fn present(&self, _: NodeId) -> bool {
        unreachable!("a ready-only operation cannot demand presence")
    }
}

impl PlanningResolver<Exact> for Ready {
    fn germ(&mut self, node: NodeId) -> DirectionResult<Germ<Exact>> {
        Ok(self.take(node, Kind::True).germ())
    }

    fn tangent(&mut self, node: NodeId) -> DirectionResult<Option<Exact>> {
        Ok(self.take(node, Kind::Planning).tangent())
    }

    fn source_tangent(&mut self, _: NodeId) -> DirectionResult<Exact> {
        unreachable!("a ready-only operation cannot demand a source")
    }

    fn probe(
        &mut self,
        _: NodeId,
        _: &Exact,
        _: OperationSite<'_>,
    ) -> DirectionResult<Option<Exact>> {
        unreachable!("a ready-only operation cannot demand a probe")
    }
}
