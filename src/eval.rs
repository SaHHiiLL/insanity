use crate::ast::AstNode;

impl AstNode {
    pub fn eval(node: AstNode) {
        match node {
            AstNode::Number(num) => {
                println!("Number: {}", num);
            }
            AstNode::Arithmetic {
                lhs,
                rhs,
                arithmetic_type,
            } => {
                arithmetic_type.eval(lhs, rhs);
            }
            _ => todo!("eval: unimplemented"),
        }
    }
}
