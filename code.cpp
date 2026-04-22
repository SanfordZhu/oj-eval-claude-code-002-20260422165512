#include <complex>
#include <cstdio>
#include <cstring>
#include <iostream>
#include <vector>
#include <algorithm>
#include <iomanip>
#include <cctype>

namespace sjtu {
class int2048 {
private:
  std::vector<uint32_t> d;
  bool neg;
  static constexpr uint32_t BASE = 1000000000u;

  void trim();
  int cmp_abs(const int2048 &) const;
  void add_abs(const int2048 &);
  void sub_abs(const int2048 &);
  static int2048 mul_abs(const int2048 &, const int2048 &);
  static void divmod_abs(const int2048 &a, const int2048 &b, int2048 &q, int2048 &r);

public:
  // Constructors
  int2048();
  int2048(long long);
  int2048(const std::string &);
  int2048(const int2048 &);

  // Integer1
  void read(const std::string &);
  void print();

  int2048 &add(const int2048 &);
  friend int2048 add(int2048, const int2048 &);

  int2048 &minus(const int2048 &);
  friend int2048 minus(int2048, const int2048 &);

  // Integer2
  int2048 operator+() const;
  int2048 operator-() const;

  int2048 &operator=(const int2048 &);

  int2048 &operator+=(const int2048 &);
  friend int2048 operator+(int2048, const int2048 &);

  int2048 &operator-=(const int2048 &);
  friend int2048 operator-(int2048, const int2048 &);

  int2048 &operator*=(const int2048 &);
  friend int2048 operator*(int2048, const int2048 &);

  int2048 &operator/=(const int2048 &);
  friend int2048 operator/(int2048, const int2048 &);

  int2048 &operator%=(const int2048 &);
  friend int2048 operator%(int2048, const int2048 &);

  friend std::istream &operator>>(std::istream &, int2048 &);
  friend std::ostream &operator<<(std::ostream &, const int2048 &);

  friend bool operator==(const int2048 &, const int2048 &);
  friend bool operator!=(const int2048 &, const int2048 &);
  friend bool operator<(const int2048 &, const int2048 &);
  friend bool operator>(const int2048 &, const int2048 &);
  friend bool operator<=(const int2048 &, const int2048 &);
  friend bool operator>=(const int2048 &, const int2048 &);
};
} // namespace sjtu

namespace sjtu {

void int2048::trim() {
  while (!d.empty() && d.back() == 0) d.pop_back();
  if (d.empty()) neg = false;
}

int int2048::cmp_abs(const int2048 &o) const {
  if (d.size() != o.d.size()) return d.size() < o.d.size() ? -1 : 1;
  for (size_t i = d.size(); i-- > 0;) {
    if (d[i] != o.d[i]) return d[i] < o.d[i] ? -1 : 1;
  }
  return 0;
}

void int2048::add_abs(const int2048 &o) {
  uint64_t carry = 0;
  size_t n = std::max(d.size(), o.d.size());
  d.resize(n);
  for (size_t i = 0; i < n; ++i) {
    uint64_t sum = carry + d[i] + (i < o.d.size() ? o.d[i] : 0);
    d[i] = static_cast<uint32_t>(sum % BASE);
    carry = sum / BASE;
  }
  if (carry) d.push_back(static_cast<uint32_t>(carry));
}

void int2048::sub_abs(const int2048 &o) {
  int64_t carry = 0;
  for (size_t i = 0; i < d.size(); ++i) {
    int64_t cur = (int64_t)d[i] - (i < o.d.size() ? o.d[i] : 0) - carry;
    if (cur < 0) { cur += BASE; carry = 1; } else { carry = 0; }
    d[i] = (uint32_t)cur;
  }
  trim();
}

int2048 int2048::mul_abs(const int2048 &a, const int2048 &b) {
  int2048 res; res.neg = false;
  res.d.assign(a.d.size() + b.d.size(), 0);
  for (size_t i = 0; i < a.d.size(); ++i) {
    uint64_t carry = 0;
    for (size_t j = 0; j < b.d.size(); ++j) {
      uint64_t cur = res.d[i + j] + (uint64_t)a.d[i] * b.d[j] + carry;
      res.d[i + j] = (uint32_t)(cur % BASE);
      carry = cur / BASE;
    }
    size_t j = b.d.size();
    while (carry) {
      uint64_t cur = res.d[i + j] + carry;
      res.d[i + j] = (uint32_t)(cur % BASE);
      carry = cur / BASE;
      ++j;
    }
  }
  res.trim();
  return res;
}

void int2048::divmod_abs(const int2048 &a, const int2048 &b, int2048 &q, int2048 &r) {
  q = int2048(); r = int2048();
  if (b.d.empty()) return;
  if (a.cmp_abs(b) < 0) { r = a; return; }
  if (b.d.size() == 1) {
    uint64_t rem = 0; q.d.assign(a.d.size(), 0);
    for (size_t i = a.d.size(); i-- > 0;) {
      uint64_t cur = rem * BASE + a.d[i];
      q.d[i] = (uint32_t)(cur / b.d[0]);
      rem = cur % b.d[0];
    }
    q.trim();
    if (rem) { r.d.push_back((uint32_t)rem); }
    r.trim();
    return;
  }
  q.d.assign(a.d.size(), 0);
  int2048 B = b; r.d.clear(); r.neg = false;
  for (size_t i = a.d.size(); i-- > 0;) {
    r.d.insert(r.d.begin(), a.d[i]);
    r.trim();
    uint32_t low = 0, high = BASE - 1, best = 0;
    while (low <= high) {
      uint32_t mid = low + ((high - low) >> 1);
      int2048 t; t.neg = false; t.d.assign(B.d.size(), 0);
      uint64_t carry = 0;
      for (size_t j = 0; j < B.d.size(); ++j) {
        uint64_t cur = (uint64_t)B.d[j] * mid + carry;
        t.d[j] = (uint32_t)(cur % BASE);
        carry = cur / BASE;
      }
      if (carry) t.d.push_back((uint32_t)carry);
      t.trim();
      int cmp;
      if (t.d.size() != r.d.size()) cmp = t.d.size() < r.d.size() ? -1 : 1;
      else {
        cmp = 0;
        for (size_t k = t.d.size(); k-- > 0;) {
          if (t.d[k] != r.d[k]) { cmp = t.d[k] < r.d[k] ? -1 : 1; break; }
        }
      }
      if (cmp <= 0) { best = mid; low = mid + 1; }
      else { if (mid == 0) break; high = mid - 1; }
    }
    if (best) {
      int2048 t; t.neg = false; t.d.assign(B.d.size(), 0);
      uint64_t carry2 = 0;
      for (size_t j = 0; j < B.d.size(); ++j) {
        uint64_t cur = (uint64_t)B.d[j] * best + carry2;
        t.d[j] = (uint32_t)(cur % BASE);
        carry2 = cur / BASE;
      }
      if (carry2) t.d.push_back((uint32_t)carry2);
      t.trim();
      int64_t c = 0;
      size_t n = std::max(r.d.size(), t.d.size());
      r.d.resize(n, 0);
      for (size_t j = 0; j < n; ++j) {
        int64_t cur = (int64_t)r.d[j] - (j < t.d.size() ? t.d[j] : 0) - c;
        if (cur < 0) { cur += BASE; c = 1; } else c = 0;
        r.d[j] = (uint32_t)cur;
      }
      r.trim();
    }
    q.d[i] = best;
  }
  q.trim();
}

// Constructors
int2048::int2048() : neg(false) {}
int2048::int2048(long long x) : neg(false) {
  if (x < 0) { neg = true; x = -x; }
  while (x) { d.push_back((uint32_t)(x % BASE)); x /= BASE; }
}
int2048::int2048(const std::string &s) { read(s); }
int2048::int2048(const int2048 &o) = default;

void int2048::read(const std::string &s) {
  d.clear(); neg = false;
  size_t i = 0; while (i < s.size() && std::isspace((unsigned char)s[i])) ++i;
  if (i < s.size() && (s[i] == '+' || s[i] == '-')) { neg = s[i] == '-'; ++i; }
  while (i < s.size() && std::isspace((unsigned char)s[i])) ++i;
  std::vector<int> digits;
  for (; i < s.size() && std::isdigit((unsigned char)s[i]); ++i) digits.push_back(s[i]-'0');
  int n = digits.size();
  for (int j = n; j > 0; j -= 9) {
    int l = std::max(0, j - 9);
    uint32_t chunk = 0;
    for (int k = l; k < j; ++k) chunk = chunk * 10 + digits[k];
    d.push_back(chunk);
  }
  trim();
}

void int2048::print() {
  if (d.empty()) { std::cout << 0; return; }
  if (neg) std::cout << '-';
  std::cout << d.back();
  for (size_t i = d.size(); i-- > 0;) {
    if (i == d.size()-1) continue;
    std::cout << std::setw(9) << std::setfill('0') << d[i];
  }
}

int2048 &int2048::add(const int2048 &o) {
  if (neg == o.neg) {
    add_abs(o);
  } else {
    int c = cmp_abs(o);
    if (c >= 0) {
      sub_abs(o);
    } else {
      int2048 tmp = o;
      tmp.sub_abs(*this);
      *this = tmp;
    }
  }
  return *this;
}

int2048 add(int2048 a, const int2048 &b) { return a.add(b); }

int2048 &int2048::minus(const int2048 &o) {
  if (neg != o.neg) {
    add_abs(o);
  } else {
    int c = cmp_abs(o);
    if (c >= 0) {
      sub_abs(o);
    } else {
      int2048 tmp = o;
      tmp.sub_abs(*this);
      tmp.neg = !tmp.neg;
      *this = tmp;
    }
  }
  return *this;
}

int2048 minus(int2048 a, const int2048 &b) { return a.minus(b); }

int2048 int2048::operator+() const { return *this; }
int2048 int2048::operator-() const { int2048 r = *this; if (!r.d.empty()) r.neg = !r.neg; return r; }

int2048 &int2048::operator=(const int2048 &o) = default;

int2048 &int2048::operator+=(const int2048 &o) { this->add(o); return *this; }
int2048 operator+(int2048 a, const int2048 &b) { return add(a, b); }

int2048 &int2048::operator-=(const int2048 &o) { this->minus(o); return *this; }
int2048 operator-(int2048 a, const int2048 &b) { return minus(a, b); }

int2048 &int2048::operator*=(const int2048 &o) {
  int2048 r = mul_abs(*this, o);
  r.neg = (this->neg != o.neg) && !r.d.empty();
  *this = r;
  return *this;
}
int2048 operator*(int2048 a, const int2048 &b) { a *= b; return a; }

int2048 &int2048::operator/=(const int2048 &o) {
  int2048 a = *this; a.neg = false;
  int2048 b = o; b.neg = false;
  int2048 q_abs, r_abs; divmod_abs(a, b, q_abs, r_abs);
  int2048 q = q_abs;
  if (!r_abs.d.empty() && (this->neg != o.neg)) {
    if (!q.d.empty()) { q.neg = true; }
    int2048 one(1);
    q.add_abs(one);
    q.trim();
  } else {
    q.neg = (this->neg != o.neg) && !q.d.empty();
  }
  *this = q;
  return *this;
}
int2048 operator/(int2048 a, const int2048 &b) { a /= b; return a; }

int2048 &int2048::operator%=(const int2048 &o) {
  int2048 a = *this; a.neg = false;
  int2048 b = o; b.neg = false;
  int2048 q_abs, r_abs; divmod_abs(a, b, q_abs, r_abs);
  int2048 r;
  if (r_abs.d.empty()) {
    r = r_abs;
  } else if (this->neg != o.neg) {
    r = b;
    r.sub_abs(r_abs);
    r.neg = o.neg;
  } else {
    r = r_abs;
    r.neg = o.neg;
  }
  r.trim();
  *this = r;
  return *this;
}
int2048 operator%(int2048 a, const int2048 &b) { a %= b; return a; }

std::istream &operator>>(std::istream &is, int2048 &x) {
  std::string s; is >> s; x.read(s); return is;
}
std::ostream &operator<<(std::ostream &os, const int2048 &x) {
  if (x.d.empty()) { os << 0; return os; }
  if (x.neg) os << '-';
  os << x.d.back();
  for (size_t i = x.d.size(); i-- > 0;) {
    if (i == x.d.size()-1) continue;
    os << std::setw(9) << std::setfill('0') << x.d[i];
  }
  return os;
}

bool operator==(const int2048 &a, const int2048 &b) { return a.neg == b.neg && a.d == b.d; }
bool operator!=(const int2048 &a, const int2048 &b) { return !(a == b); }
bool operator<(const int2048 &a, const int2048 &b) {
  if (a.neg != b.neg) return a.neg;
  int c = a.cmp_abs(b);
  return a.neg ? c > 0 : c < 0;
}
bool operator>(const int2048 &a, const int2048 &b) { return b < a; }
bool operator<=(const int2048 &a, const int2048 &b) { return !(b < a); }
bool operator>=(const int2048 &a, const int2048 &b) { return !(a < b); }

} // namespace sjtu

#ifndef ONLINE_JUDGE
int main() {
  using sjtu::int2048;
  int2048 a("12345678901234567890"), b("-987654321"), c;
  c = a + b;
  std::cout << c << "\n";
  std::cout << (int2048("10") / int2048("-3")) << "\n";
  std::cout << (int2048("-10") / int2048("3")) << "\n";
  std::cout << (int2048("10") % int2048("-3")) << "\n";
  std::cout << (int2048("-10") % int2048("3")) << "\n";
  return 0;
}
#endif
