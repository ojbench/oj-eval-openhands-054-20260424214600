
#include <iostream>
#include <string>
#include <vector>
#include <algorithm>
#include <sstream>

using namespace std;

struct Term {
    long long a;
    int b, c, d;

    Term(long long a = 0, int b = 0, int c = 0, int d = 0) : a(a), b(b), c(c), d(d) {}

    bool operator<(const Term& other) const {
        if (b != other.b) return b > other.b;
        if (c != other.c) return c > other.c;
        return d > other.d;
    }

    bool is_similar(const Term& other) const {
        return b == other.b && c == other.c && d == other.d;
    }
};

struct Poly {
    vector<Term> terms;

    Poly() {}
    Poly(vector<Term> t) : terms(t) {}

    void simplify() {
        if (terms.empty()) return;
        sort(terms.begin(), terms.end());
        vector<Term> res;
        for (const auto& t : terms) {
            if (t.a == 0) continue;
            if (!res.empty() && res.back().is_similar(t)) {
                res.back().a += t.a;
                if (res.back().a == 0) res.pop_back();
            } else {
                res.push_back(t);
            }
        }
        terms = res;
    }

    Poly operator+(const Poly& other) const {
        Poly res = *this;
        res.terms.insert(res.terms.end(), other.terms.begin(), other.terms.end());
        res.simplify();
        return res;
    }

    Poly operator-(const Poly& other) const {
        Poly res = *this;
        for (auto t : other.terms) {
            res.terms.push_back(Term(-t.a, t.b, t.c, t.d));
        }
        res.simplify();
        return res;
    }

    Poly operator*(const Poly& other) const {
        Poly res;
        for (const auto& t1 : terms) {
            for (const auto& t2 : other.terms) {
                res.terms.push_back(Term(t1.a * t2.a, t1.b + t2.b, t1.c + t2.c, t1.d + t2.d));
            }
        }
        res.simplify();
        return res;
    }

    Poly derivate() const {
        Poly res;
        for (const auto& t : terms) {
            if (t.b > 0) res.terms.push_back(Term(t.a * t.b, t.b - 1, t.c, t.d));
            if (t.c > 0) res.terms.push_back(Term(t.a * t.c, t.b, t.c - 1, t.d + 1));
            if (t.d > 0) res.terms.push_back(Term(-t.a * t.d, t.b, t.c + 1, t.d - 1));
        }
        res.simplify();
        return res;
    }

    string to_string() const {
        if (terms.empty()) return "0";
        string res = "";
        for (size_t i = 0; i < terms.size(); ++i) {
            long long a = terms[i].a;
            int b = terms[i].b, c = terms[i].c, d = terms[i].d;
            if (a > 0 && i > 0) res += "+";
            if (a == -1 && (b || c || d)) res += "-";
            else if (a == 1 && (b || c || d)) { /* nothing */ }
            else if (a != 0 || (!b && !c && !d)) res += std::to_string(a);

            if (b) {
                res += "x";
                if (b > 1) res += "^" + std::to_string(b);
            }
            if (c) {
                res += "sin";
                if (c > 1) res += "^" + std::to_string(c);
                res += "x";
            }
            if (d) {
                res += "cos";
                if (d > 1) res += "^" + std::to_string(d);
                res += "x";
            }
        }
        return res;
    }
};

struct Frac {
    Poly p, q;

    Frac() {}
    Frac(long long val) {
        p.terms.push_back(Term(val, 0, 0, 0));
        q.terms.push_back(Term(1, 0, 0, 0));
    }
    Frac(Poly p, Poly q) : p(p), q(q) {}

    Frac operator+(const Frac& other) const {
        return Frac(p * other.q + other.p * q, q * other.q);
    }
    Frac operator-(const Frac& other) const {
        return Frac(p * other.q - other.p * q, q * other.q);
    }
    Frac operator*(const Frac& other) const {
        return Frac(p * other.p, q * other.q);
    }
    Frac operator/(const Frac& other) const {
        return Frac(p * other.q, q * other.p);
    }

    Frac derivate() const {
        return Frac(p.derivate() * q - q.derivate() * p, q * q);
    }

    void output() const {
        string s1 = p.to_string();
        string s2 = q.to_string();
        if (s2 == "1") {
            cout << s1 << endl;
        } else if (s1 == "0") {
            cout << "0" << endl;
        } else {
            if (p.terms.size() > 1) cout << "(" << s1 << ")";
            else cout << s1;
            cout << "/";
            if (q.terms.size() > 1) cout << "(" << s2 << ")";
            else cout << s2;
            cout << endl;
        }
    }
};

long long get_number(const string& s, int& i) {
    long long res = 0;
    bool has_num = false;
    int sign = 1;
    if (i < s.size() && s[i] == '-') {
        sign = -1;
        i++;
    } else if (i < s.size() && s[i] == '+') {
        i++;
    }
    while (i < s.size() && isdigit(s[i])) {
        res = res * 10 + (s[i] - '0');
        i++;
        has_num = true;
    }
    if (!has_num) return sign;
    return sign * res;
}

Term parse_term(const string& s, int& i, int end) {
    long long a = 1;
    int b = 0, c = 0, d = 0;
    if (i < end && (isdigit(s[i]) || s[i] == '-' || s[i] == '+')) {
        int start = i;
        if (s[i] == '-' || s[i] == '+') {
            if (i + 1 < end && isdigit(s[i+1])) a = get_number(s, i);
            else {
                a = (s[i] == '-' ? -1 : 1);
                i++;
            }
        } else {
            a = get_number(s, i);
        }
    }
    while (i < end) {
        if (s[i] == 'x') {
            i++;
            if (i < end && s[i] == '^') {
                i++;
                b += get_number(s, i);
            } else b += 1;
        } else if (i + 2 < end && s.substr(i, 3) == "sin") {
            i += 3;
            if (i < end && s[i] == 'x') {
                i++;
                c += 1;
            } else if (i < end && s[i] == '^') {
                i++;
                c += get_number(s, i);
                if (i < end && s[i] == 'x') i++;
            }
        } else if (i + 2 < end && s.substr(i, 3) == "cos") {
            i += 3;
            if (i < end && s[i] == 'x') {
                i++;
                d += 1;
            } else if (i < end && s[i] == '^') {
                i++;
                d += get_number(s, i);
                if (i < end && s[i] == 'x') i++;
            }
        } else break;
    }
    return Term(a, b, c, d);
}

Frac parse_expr(const string& s, int& i, int end);

Frac parse_factor(const string& s, int& i, int end) {
    if (i < end && s[i] == '(') {
        i++;
        Frac res = parse_expr(s, i, end);
        if (i < end && s[i] == ')') i++;
        return res;
    } else {
        Poly p;
        p.terms.push_back(parse_term(s, i, end));
        p.simplify();
        return Frac(p, Poly({Term(1, 0, 0, 0)}));
    }
}

Frac parse_term_frac(const string& s, int& i, int end) {
    Frac res = parse_factor(s, i, end);
    while (i < end && (s[i] == '*' || s[i] == '/')) {
        char op = s[i++];
        Frac next = parse_factor(s, i, end);
        if (op == '*') res = res * next;
        else res = res / next;
    }
    return res;
}

Frac parse_expr(const string& s, int& i, int end) {
    Frac res = parse_term_frac(s, i, end);
    while (i < end && (s[i] == '+' || s[i] == '-')) {
        char op = s[i++];
        Frac next = parse_term_frac(s, i, end);
        if (op == '+') res = res + next;
        else res = res - next;
    }
    return res;
}

int main() {
    string s;
    if (!(cin >> s)) return 0;
    int i = 0;
    Frac f = parse_expr(s, i, s.size());
    f.output();
    f.derivate().output();
    return 0;
}
