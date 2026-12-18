#include <climits>
#include <Rcpp.h>
#include <algorithm>
#include <cstdint>
#include <numeric>
#include <utility>
#include <vector>

using SparseRow = std::vector<std::pair<int, int>>;

static int root(std::vector<int>& parent, int node) {
    while (parent[node] != node) {
        parent[node] = parent[parent[node]];
        node = parent[node];
    }
    return node;
}

static int inverse_mod(int value, int prime) {
    std::int64_t inverse = 1;
    std::int64_t power = value;
    for (int exponent = prime - 2; exponent > 0; exponent >>= 1) {
        if (exponent & 1) inverse = (inverse * power) % prime;
        power = (power * power) % prime;
    }
    return static_cast<int>(inverse);
}

static int rank_mod(const std::vector<SparseRow>& rows, int dimension, int prime) {
    std::vector<std::vector<int>> pivot_rows(dimension);
    std::vector<int> reduced(dimension);
    int rank = 0;
    for (const auto& row : rows) {
        std::fill(reduced.begin(), reduced.end(), 0);
        for (const auto& entry : row) {
            const int value = reduced[entry.first] + entry.second;
            reduced[entry.first] = value < 0 ? value + prime : (value == prime ? 0 : value);
        }
        for (int col = 0; col < dimension; ++col) {
            const int coefficient = reduced[col];
            if (coefficient == 0) continue;
            const auto& pivot = pivot_rows[col];
            if (pivot.empty()) {
                ++rank;
                if (rank == dimension) return rank;
                const int inverse = inverse_mod(coefficient, prime);
                auto& basis = pivot_rows[col];
                basis.resize(dimension);
                for (int j = col + 1; j < dimension; ++j) {
                    basis[j] = (static_cast<std::int64_t>(reduced[j]) * inverse) % prime;
                }
                break;
            }
            for (int j = col + 1; j < dimension; ++j) {
                if (pivot[j] == 0) continue;
                const int subtract = (static_cast<std::int64_t>(coefficient) * pivot[j]) % prime;
                const int value = reduced[j] - subtract;
                reduced[j] = value < 0 ? value + prime : value;
            }
        }
    }
    return rank;
}

static bool is_prime(int candidate) {
    for (int d = 3; static_cast<std::int64_t>(d) * d <= candidate; d += 2) {
        if (candidate % d == 0) return false;
    }
    return true;
}

static int prime_at(std::size_t index) {
    static std::vector<int> primes {2147483647};
    while (primes.size() <= index) {
        int candidate = primes.back() - 2;
        while (!is_prime(candidate)) candidate -= 2;
        if (candidate <= (1 << 30)) Rcpp::stop("Insufficient primes for rank certification");
        primes.push_back(candidate);
    }
    return primes[index];
}

static int rational_rank(const std::vector<SparseRow>& rows, int dimension) {
    const int upper = std::min(dimension, static_cast<int>(rows.size()));
    int rank = 0;
    for (std::size_t index = 0; upper > 0; ++index) {
        rank = std::max(rank, rank_mod(rows, dimension, prime_at(index)));
        if (rank == upper) break;
        // Any (rank+1)-minor is divisible by every tested prime. Each boundary
        // row has Euclidean norm <= 2, so Hadamard bounds its absolute value
        // by 2^(rank+1). Each distinct prime is > 2^30.
        if (30 * (index + 1) >= static_cast<std::size_t>(rank + 1)) break;
    }
    return rank;
}

static std::pair<int, int> betti_at(const Rcpp::NumericMatrix& weight, double threshold) {
    const int n = weight.nrow();
    std::vector<int> parent(n), chord(n * n, -1);
    std::vector<bool> edge(n * n, false);
    std::iota(parent.begin(), parent.end(), 0);
    int components = n;
    int dimension = 0;
    for (int a = 0; a < n; ++a) {
        for (int b = 0; b < n; ++b) {
            if (a == b || !(weight(a, b) >= threshold)) continue;
            const int index = a * n + b;
            edge[index] = true;
            const int start = root(parent, a);
            const int end = root(parent, b);
            if (start == end) {
                chord[index] = dimension++;
            } else {
                parent[end] = start;
                --components;
            }
        }
    }
    if (dimension == 0) return {components, 0};

    // Restriction to non-tree edges is an isomorphism on the cycle space.
    auto add_edge = [&chord](SparseRow& row, int index, int sign) {
        if (chord[index] >= 0) row.emplace_back(chord[index], sign);
    };
    std::vector<SparseRow> boundaries;
    for (int a = 0; a < n; ++a) {
        for (int c = 0; c < n; ++c) {
            const int shortcut = a * n + c;
            int anchor = -1;
            for (int b = 0; b < n; ++b) {
                const int ab = a * n + b;
                const int bc = b * n + c;
                if (!edge[ab] || !edge[bc]) continue;
                SparseRow row;
                if (edge[shortcut]) {
                    add_edge(row, shortcut, -1);
                } else {
                    // Match the original nonregular implementation: an absent
                    // shortcut, including a == c, survives as a forbidden face.
                    if (anchor < 0) {
                        anchor = b;
                        continue;
                    }
                    add_edge(row, a * n + anchor, -1);
                    add_edge(row, anchor * n + c, -1);
                }
                add_edge(row, ab, 1);
                add_edge(row, bc, 1);
                if (!row.empty()) boundaries.push_back(std::move(row));
            }
        }
    }
    return {components, dimension - rational_rank(boundaries, dimension)};
}

// [[Rcpp::export]]
Rcpp::IntegerMatrix betti01_weights(Rcpp::NumericMatrix weight, Rcpp::NumericVector thresholds) {
    if (weight.nrow() != weight.ncol()) Rcpp::stop("Expected a square weight matrix");
    Rcpp::IntegerMatrix values(thresholds.size(), 2);
    for (R_xlen_t i = 0; i < thresholds.size(); ++i) {
        const auto result = betti_at(weight, thresholds[i]);
        values(i, 0) = result.first;
        values(i, 1) = result.second;
    }
    Rcpp::colnames(values) = Rcpp::CharacterVector::create("beta0", "beta1");
    return values;
}
// Exact rational sparse row elimination. Fails closed if a reduced coefficient
// cannot be stored safely. Each intermediate product of two 31-bit magnitudes
// and their difference fits in signed int64_t.
struct ExactRows {
    std::vector<SparseRow> piv;
    int rank=0;
    explicit ExactRows(int dim):piv(dim){}
    static long long gcd0(long long a,long long b){while(b){auto t=a%b; a=b; b=t;}return a<0?-a:a;}
    void add(SparseRow r){
        std::sort(r.begin(),r.end());
        while(!r.empty()){
            int k=r[0].first;
            auto& p=piv[k];
            if (p.empty()) {p=std::move(r);++rank;return;}
            long long a=p[0].second,b=r[0].second;
            SparseRow t; t.reserve(r.size()+p.size());
            long long g=0;
            for(size_t i=1,j=1;i<r.size()||j<p.size();){
                int ci=i<r.size()?r[i].first:INT_MAX,cj=j<p.size()?p[j].first:INT_MAX;
                int c=std::min(ci,cj);
                long long v=0;
                if(ci==c) v=a*r[i++].second;
                if(cj==c) v-=b*p[j++].second;
                if(v){
                  if(v < -2147483647LL || v > 2147483647LL) Rcpp::stop("overflow in exact elimination");
                  t.emplace_back(c,(int)v); if(g!=1)g=gcd0(g,v);
                }
            }
            if(g>1) for(auto& e:t) e.second/=g;
            r.swap(t);
        }
    }
};
// Nonregular path complex, as implemented by pathhomology_clean.R.
// dim Z2 = |A2|-rank(D2); dim B2 = rank(D3)-rank(P_forbidden D3).
// Column identities are path tuples, including repeated non-neighbouring nodes.
static int beta2_at(const Rcpp::NumericMatrix& w, double q) {
    int n=w.nrow(),d=n*n;
    std::vector<std::vector<int>> out(n);
    std::vector<bool> edge(d,false);
    for(int i=0;i<n;i++)for(int j=0;j<n;j++)if(i!=j && w(i,j)>=q){out[i].push_back(j);edge[i*n+j]=true;}
    ExactRows D2(d);
    int n2=0;
    std::vector<int> idx(n*d,-1);
    int cnt=0;
    auto face=[&](int a,int b,int c){
        int& x=idx[a*d+b*n+c];
        if(x<0)x=cnt++;
        return x;
    };
    for(int a=0;a<n;a++)for(int b:out[a])for(int c:out[b]){
        ++n2;face(a,b,c);D2.add({{a*n+b,1},{a*n+c,-1},{b*n+c,1}});
    }
    if(n2==D2.rank)return 0;
    // Put forbidden faces before allowed faces to keep the elimination sparse.
    std::vector<SparseRow> rows;
    for(int a=0;a<n;a++)for(int b:out[a])for(int c:out[b])for(int z:out[c]){
        rows.push_back({{face(b,c,z),1},{face(a,c,z),-1},{face(a,b,z),1},{face(a,b,c),-1}});
    }
    ExactRows D3(cnt),P(cnt-n2);
    for(auto& r:rows){
        SparseRow f;
        for(auto& x:r){
            if(x.first>=n2){x.first-=n2;f.push_back(x);}
            else x.first=cnt-1-x.first;
        }
        P.add(std::move(f));
        D3.add(std::move(r));
    }
    int v=n2-D2.rank-D3.rank+P.rank;
    if(v<0)Rcpp::stop("negative beta2");
    return v;
}
// [[Rcpp::export]]
Rcpp::IntegerMatrix betti012_weights(Rcpp::NumericMatrix weight,Rcpp::NumericVector thresholds){
  Rcpp::IntegerMatrix v(thresholds.size(),3);
  for(int i=0;i<thresholds.size();i++){
    auto z=betti_at(weight,thresholds[i]);v(i,0)=z.first;v(i,1)=z.second;
    v(i,2)=beta2_at(weight,thresholds[i]);
  }
  Rcpp::colnames(v)=Rcpp::CharacterVector::create("beta0","beta1","beta2");return v;
}
// [[Rcpp::export]]
Rcpp::NumericMatrix directed_switch(Rcpp::NumericMatrix A) {
    auto B=Rcpp::clone(A);
    std::vector<std::pair<int,int>> e;
    for(int j=0;j<B.ncol();++j)for(int i=0;i<B.nrow();++i) if(i!=j && B(i,j)>0)e.emplace_back(i,j);
    int m=e.size();if(m<2)return B;
    for(int it=0;it<std::max(20,10*m);it++){
       int i=R::runif(0,m),j=R::runif(0,m-1);if(j>=i)++j;
       int a=e[i].first,b=e[i].second,c=e[j].first,d=e[j].second;
       if(a==d||b==c||B(a,d)||B(c,b))continue;
       B(a,b)=B(c,d)=0;B(a,d)=B(c,b)=1;e[i].second=d;e[j].second=b;
    }
    return B;
}
