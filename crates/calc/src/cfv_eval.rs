use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
use xlcalc_formula::formula::Node;
use xlcalc_parser::ast::BinOp;

impl crate::host::BookRef<'_> {
    pub fn dv_list_source_ok(&self, text: &str, anchor: CellAddr) -> bool {
        let Ok((f, _)) =
            self.model
                .compile_normalized(text.trim_start_matches('='), anchor, self.compile_env())
        else {
            return false;
        };
        let mut has_op = false;
        xlcalc_formula::formula::walk(&f.root, &mut |n| {
            has_op |= matches!(
                n,
                Node::Binary(BinOp::Range | BinOp::Intersect | BinOp::Union, ..)
            );
        });
        if has_op {
            return false;
        }
        let mut ctx = crate::eval::EvalCtx::new(*self, anchor);
        match ctx.eval(&f.root) {
            xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Area(a)) => {
                a.rect.r0 == a.rect.r1 || a.rect.c0 == a.rect.c1
            }
            _ => false,
        }
    }

    pub fn cfv_eval(&self, text: &str, anchor: CellAddr, host: CellAddr) -> Value {
        let Ok((f, _)) =
            self.model
                .compile_normalized(text.trim_start_matches('='), anchor, self.compile_env())
        else {
            return Value::Error(xlcalc_core::XlError::VALUE);
        };
        let mut ctx = crate::eval::EvalCtx::new(*self, host);
        crate::eval::eval_formula(&mut ctx, &f.root)
    }

    pub fn eval_function_values(
        &self,
        name: &str,
        args: &[Option<Value>],
        refs: &[Option<String>],
        anchor: CellAddr,
        host: CellAddr,
    ) -> Option<Value> {
        let by_value = |i: usize| {
            !matches!(refs.get(i), Some(Some(_))) && matches!(args.get(i), Some(Some(_)))
        };
        let mut text = format!("{name}(");
        for (i, _) in args.iter().enumerate() {
            if i > 0 {
                text.push(',');
            }
            if let Some(Some(r)) = refs.get(i) {
                text.push_str(r);
            } else if by_value(i) {
                text.push('0');
            }
        }
        text.push(')');
        let (mut f, _) = self
            .model
            .compile_normalized(&text, anchor, self.compile_env())
            .ok()?;
        let mut root = &mut f.root;
        while let Node::Ws { node, .. } = root {
            root = node;
        }
        let Node::Func { args: nodes, .. } = &mut *root else {
            return None;
        };
        if nodes.len() != args.len() {
            return None;
        }
        for (i, n) in nodes.iter_mut().enumerate() {
            if by_value(i) {
                if let Some(Some(v)) = args.get(i) {
                    *n = Node::Lit(v.clone());
                }
            }
        }
        let mut ctx = crate::eval::EvalCtx::new(*self, host);
        Some(crate::eval::finalize_keeping_nil(ctx.call_back(root)))
    }
    pub fn cfv_truthy(&self, text: &str, anchor: CellAddr, host: CellAddr) -> bool {
        match self.cfv_eval(text, anchor, host) {
            Value::Bool(b) => b,
            Value::Number(n) => n != 0.0,
            _ => false,
        }
    }
}
