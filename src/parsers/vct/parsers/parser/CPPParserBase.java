package vct.parsers.parser;

import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.tree.ParseTree;

import java.util.HashSet;
import java.util.Set;

public abstract class CPPParserBase extends Parser
{
    protected CPPParserBase(TokenStream input)
    {
        super(input);
    }

    /** Names of the structs, classes, typedefs and type parameters so far. */
    private final Set<String> classNames = new HashSet<>();

    /** Records the name of a struct or class once its definition is parsed. */
    protected void collectClassName(ParserRuleContext classSpecifier) {
        ParseTree head = classSpecifier.getChild(0);
        for (int i = 0; i < head.getChildCount(); i++) {
            ParseTree child = head.getChild(i);
            if (child.getClass().getSimpleName().startsWith("ClassHeadName")) {
                ParseTree className = child.getChild(child.getChildCount() - 1);
                classNames.add(className.getText());
            }
        }
    }

    /** Records the name that a typedef declares, which is its last token. */
    protected void collectTypedefName(ParserRuleContext declaration) {
        if (!declaration.getStart().getText().equals("typedef")) return;
        Token name = getTokenStream().LT(-2);
        if (name != null && name.getText().matches("[A-Za-z_][A-Za-z_0-9]*")) {
            classNames.add(name.getText());
        }
    }

    /** Records the name of a type parameter: the T of template <class T>. */
    protected void collectTypeParameter(ParserRuleContext parameter) {
        if (parameter.getChildCount() == 2) {
            classNames.add(parameter.getChild(1).getText());
        }
    }

    /**
     * Whether the next tokens start a declaration of a variable with a class
     * type, e.g. `P *q;` or `P p;`. Without this, `P *q;` would be parsed as
     * a multiplication.
     */
    protected boolean startsWithClassName() {
        Token first = getTokenStream().LT(1);
        if (first == null || !classNames.contains(first.getText())) return false;
        Token second = getTokenStream().LT(2);
        if (second == null) return false;
        String next = second.getText();
        return !next.equals("::") && !next.equals("(") && !next.equals(".") && !next.equals("=");
    }

    protected boolean IsPureSpecifierAllowed()
    {
        try
        {
            var x = this._ctx; // memberDeclarator
            var c = x.getChild(0).getChild(0);
            var c2 = c.getChild(0);
            var p = c2.getChild(1);
            if (p == null) return false;
            return (p instanceof vct.antlr4.generated.CPPParser.ParametersAndQualifiersContext);
        }
        catch (Exception e)
        {
        }
        return false;
    }
}