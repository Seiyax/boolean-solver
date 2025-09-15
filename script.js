/* ---------------- tokenizer ---------------- */
function tokenize(input){
  const tokens=[];
  const re=/\s*(<=|>=|==|!=|&&|\|\||[()!%*+\-\/]|<|>|[A-Za-z_][A-Za-z0-9_]*|[0-9]+(?:\.[0-9]+)?)\s*/g;
  let m;
  while((m=re.exec(input))!==null){ tokens.push(m[1]); }
  return tokens;
}

/* ---------------- parser ---------------- */
function parse(tokens){
  let i=0;
  function peek(){ return tokens[i]; }
  function consume(t){ if(t && peek()!==t) throw Error("Expected "+t+" got "+peek()); return tokens[i++]; }

  function parsePrimary(){
    if(peek()==='('){
      consume('(');
      const expr=parseExpression();
      if(peek()!==')') throw Error("Expected )");
      consume(')');
      return {type:'Paren',expr};
    }
    if(/^[0-9]/.test(peek())) return {type:'Literal',value:parseFloat(consume())};
    if(/^true$/i.test(peek())){ consume(); return {type:'Literal',value:true}; }
    if(/^false$/i.test(peek())){ consume(); return {type:'Literal',value:false}; }
    throw Error("Unexpected token "+peek());
  }

  function parseMultiplicative(){
    let node=parsePrimary();
    while(['*','/','%'].includes(peek())){
      const op=consume();
      node={type:'Binary',op,left:node,right:parsePrimary()};
    }
    return node;
  }

  function parseAdditive(){
    let node=parseMultiplicative();
    while(['+','-'].includes(peek())){
      const op=consume();
      node={type:'Binary',op,left:node,right:parseMultiplicative()};
    }
    return node;
  }

  function parseRelational(){
    let node=parseAdditive();
    while(['<','>','<=','>=','==','!='].includes(peek())){
      const op=consume();
      node={type:'Binary',op,left:node,right:parseAdditive()};
    }
    return node;
  }

  function parseNot(){
    if(peek()==='!' || /^not$/i.test(peek())){
      const op=consume();
      return {type:'Unary',op,operand:parseNot()};
    }
    return parseRelational();
  }

  function parseAnd(){
    let node=parseNot();
    while(peek()==='&&' || /^and$/i.test(peek())){
      const op=consume();
      node={type:'Binary',op,left:node,right:parseNot()};
    }
    return node;
  }

  function parseOr(){
    let node=parseAnd();
    while(peek()==='||' || /^or$/i.test(peek())){
      const op=consume();
      node={type:'Binary',op,left:node,right:parseAnd()};
    }
    return node;
  }

  function parseExpression(){ return parseOr(); }

  const ast=parseExpression();
  if(i<tokens.length) throw Error("Unexpected token "+peek());
  return ast;
}


/* ---------------- printers ---------------- */
function isLiteral(node){ return node && node.type==='Literal'; }

function astToCompact(node) {
  if (!node) return '';
  switch (node.type) {
    case 'Literal':
      return (typeof node.value === 'boolean')
        ? String(node.value).toUpperCase()
        : node.value;
    case 'Unary':
      return (node.op === '!')
        ? "!" + astToCompact(node.operand)
        : node.op.toUpperCase() + " " + astToCompact(node.operand);
    case 'Binary':
      return astToCompact(node.left) + ' ' + node.op + ' ' + astToCompact(node.right);
    case 'Paren':
      if (node.expr.type === 'Literal' && typeof node.expr.value === 'boolean') {
        return String(node.expr.value).toUpperCase();
      }
      return '(' + astToCompact(node.expr) + ')';
  }
}

/* ---------------- AST utilities ---------------- */
function replaceNode(node, target, replacement){
  if(node===target) return replacement;
  switch(node.type){
    case 'Literal': return node;
    case 'Unary': return {...node, operand: replaceNode(node.operand, target, replacement)};
    case 'Binary': return {...node, left: replaceNode(node.left, target, replacement), right: replaceNode(node.right, target, replacement)};
    case 'Paren': return {...node, expr: replaceNode(node.expr, target, replacement)};
  }
}

function evaluateNode(node) {
  switch (node.type) {
    case 'Literal':
      return node.value;

    case 'Unary': {
      const val = evaluateNode(node.operand);
      if (node.op === '!' || /^not$/i.test(node.op)) {
        return !val;
      }
      throw Error("Unknown unary operator " + node.op);
    }

    case 'Binary': {
      const l = evaluateNode(node.left), r = evaluateNode(node.right);
      switch (node.op) {
        case '*': return l * r;
        case '/': return l / r;
        case '%': return l % r;
        case '+': return l + r;
        case '-': return l - r;
        case '<': return l < r;
        case '>': return l > r;
        case '<=': return l <= r;
        case '>=': return l >= r;
        case '==': return l == r;
        case '!=': return l != r;
        case '&&': case 'AND': case 'and': return l && r;
        case '||': case 'OR': case 'or': return l || r;
        default: throw Error("Unknown binary operator " + node.op);
      }
    }

    case 'Paren':
      return evaluateNode(node.expr);

    default:
      throw Error("Unknown node type " + node.type);
  }
}


/* ---------------- Left-to-right finder ---------------- */
function findFirstLeftToRight(node, pred) {
  if (!node) return null;

  if (node.type === 'Paren') {
    // Try inside parentheses first (leftmost)
    const inner = findFirstLeftToRight(node.expr, pred);
    if (inner) return inner;
    return pred(node) ? node : null;
  }

  if (node.type === 'Unary') {
    if (pred(node)) return node;
    return findFirstLeftToRight(node.operand, pred);
  }

  if (node.type === 'Binary') {
    // check left subtree first, then the node itself, then right subtree
    const left = findFirstLeftToRight(node.left, pred);
    if (left) return left;
    if (pred(node)) return node;
    return findFirstLeftToRight(node.right, pred);
  }

  return pred(node) ? node : null;
}

/* ---------------- Phase searchers ---------------- */
function findArithmeticReducible(ast){
  return findFirstLeftToRight(ast, n =>
    (n.type==='Binary' && ['*','/','%','+','-'].includes(n.op) &&
      isLiteral(n.left) && isLiteral(n.right)) ||
    (n.type==='Paren' && n.expr.type==='Literal')
  );
}

function findRelationalReducible(ast){
  return findFirstLeftToRight(ast, n =>
    n.type==='Binary' && ['<','>','<=','>=','==','!='].includes(n.op) &&
    isLiteral(n.left) && isLiteral(n.right)
  );
}

function findLogicalReducible(ast){
  return findFirstLeftToRight(ast, n =>
    (n.type==='Unary' && (String(n.op).toLowerCase()==='not'||n.op==='!') && isLiteral(n.operand)) ||
    (n.type==='Binary' && ['and','&&','or','||'].includes(String(n.op).toLowerCase()) && isLiteral(n.left) && isLiteral(n.right)) ||
    (n.type==='Paren' && n.expr.type==='Literal')
  );
}

/* ---------------- Stepper (leftmost-parenthesis-first) ---------------- */
let currentAst=null, stepsDisplay=[];

const exprInput=document.getElementById('expr');
const stepsDisplayDiv=document.getElementById('stepsDisplay');
const errDiv=document.getElementById('err');
const finalDiv=document.getElementById('final');

function renderSteps(){ stepsDisplayDiv.innerHTML=stepsDisplay.join("\n"); }

function applyReplacement(targetNode){
  const val = evaluateNode(targetNode);
  const replacement = { type: 'Literal', value: val };

  const oldStep = astToCompact(currentAst);

  currentAst = replaceNode(currentAst, targetNode, replacement);

  const newStepPlain = astToCompact(currentAst);

  if (oldStep !== newStepPlain) {
    stepsDisplay.push(newStepPlain);
  }
}

function stepOnce(){
  // 1) If there's a leftmost parenthesis whose expr is NOT a literal, reduce *inside it first*
  const leftmostParen = findFirstLeftToRight(currentAst, n => n.type==='Paren' && n.expr.type!=='Literal');
  if (leftmostParen) {
    // Try reductions inside that parenthesis (respecting precedence & left-to-right)
    let target = findArithmeticReducible(leftmostParen.expr);
    if (target){ applyReplacement(target); return true; }

    target = findRelationalReducible(leftmostParen.expr);
    if (target){ applyReplacement(target); return true; }

    target = findLogicalReducible(leftmostParen.expr);
    if (target){ applyReplacement(target); return true; }

    // If nothing found, as a fallback, try to reduce the paren itself (if its expr is literal)
    if (leftmostParen.expr.type === 'Literal') {
      applyReplacement(leftmostParen);
      return true;
    }
    return false;
  }

  // 2) No non-literal parentheses left — reduce across the whole AST in precedence order
  let target = findArithmeticReducible(currentAst);
  if(target){ applyReplacement(target); return true; }
  target = findRelationalReducible(currentAst);
  if(target){ applyReplacement(target); return true; }
  target = findLogicalReducible(currentAst);
  if(target){ applyReplacement(target); return true; }
  return false;
}

/* ---------------- UI handlers ---------------- */
document.getElementById('step').onclick=()=>{
  errDiv.textContent='';
  try{
    if(!currentAst){
      currentAst=parse(tokenize(exprInput.value));
      stepsDisplay=[astToCompact(currentAst)];
      renderSteps(); finalDiv.textContent=''; return;
    }
    if(!stepOnce()){
      const result=evaluateNode(currentAst);
      finalDiv.innerHTML='Final result: <span class="highlight">'+(typeof result==='boolean'?String(result).toUpperCase():result)+'</span>';
    }
    renderSteps();
  }catch(e){ errDiv.textContent=e.message; }
};

document.getElementById('run').onclick=()=>{
  errDiv.textContent='';
  try{
    currentAst=parse(tokenize(exprInput.value));
    stepsDisplay=[astToCompact(currentAst)];
    while(stepOnce()){}
    renderSteps();
    const result=evaluateNode(currentAst);
    finalDiv.innerHTML='Final result: <span class="highlight">'+(typeof result==='boolean'?String(result).toUpperCase():result)+'</span>';
  }catch(e){ errDiv.textContent=e.message; }
};

document.getElementById('reset').onclick=()=>{
  currentAst=null; stepsDisplay=[];
  stepsDisplayDiv.innerHTML='(no steps yet)'; finalDiv.textContent=''; errDiv.textContent='';
};

document.getElementById('copy').onclick=()=>{
  navigator.clipboard.writeText(stepsDisplay.join("\n"));
};
