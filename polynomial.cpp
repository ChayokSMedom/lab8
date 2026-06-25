#include <vector>
#include <algorithm>
#include <stdexcept>
#include <locale>
#include <clocale>
#include <string>
#include <iostream>
#include <functional>
#include <fstream>
#include <set>
#include <unordered_set>
#include <sstream>

using namespace std;

void setup_russian_locale() {
    setlocale(LC_ALL, "ru_RU.UTF-8");
}

template <typename T>
class Polynomial {
private:
    std::vector<T> coeffs;

    void trim_zeros() {
        while (!coeffs.empty() && coeffs.back() == T(0)) {
            coeffs.pop_back();
        }
    }

    void resize_to(size_t new_size) {
        coeffs.resize(new_size, T(0));
    }

public:
    Polynomial() : coeffs() {}

    Polynomial(const std::vector<T>& coefficients) : coeffs(coefficients) {
        trim_zeros();
    }

    Polynomial(const T& constant) : coeffs(1, constant) {
        if (constant == T(0)) {
            coeffs.clear();
        }
    }

    Polynomial(const Polynomial& other) = default;

    Polynomial& operator=(const Polynomial& other) = default;

    ~Polynomial() = default;

    int degree() const {
        if (coeffs.empty()) return -1;
        return static_cast<int>(coeffs.size()) - 1;
    }

    T coefficient(size_t i) const {
        if (i >= coeffs.size()) return T(0);
        return coeffs[i];
    }

    void set_coefficient(size_t i, const T& value) {
        if (i >= coeffs.size()) {
            coeffs.resize(i + 1, T(0));
        }
        coeffs[i] = value;
        trim_zeros();
    }

    T evaluate(const T& x) const {
        if (coeffs.empty()) return T(0);
        T result = T(0);
        T power = T(1);
        for (size_t i = 0; i < coeffs.size(); ++i) {
            result = result + coeffs[i] * power;
            power = power * x;
        }
        return result;
    }

    Polynomial& operator+=(const Polynomial& other) {
        size_t max_size = std::max(coeffs.size(), other.coeffs.size());
        resize_to(max_size);
        for (size_t i = 0; i < other.coeffs.size(); ++i) {
            coeffs[i] = coeffs[i] + other.coeffs[i];
        }
        trim_zeros();
        return *this;
    }

    Polynomial& operator-=(const Polynomial& other) {
        size_t max_size = std::max(coeffs.size(), other.coeffs.size());
        resize_to(max_size);
        for (size_t i = 0; i < other.coeffs.size(); ++i) {
            coeffs[i] = coeffs[i] - other.coeffs[i];
        }
        trim_zeros();
        return *this;
    }

    Polynomial& operator*=(const Polynomial& other) {
        if (coeffs.empty() || other.coeffs.empty()) {
            coeffs.clear();
            return *this;
        }
        std::vector<T> new_coeffs(coeffs.size() + other.coeffs.size() - 1, T(0));
        for (size_t i = 0; i < coeffs.size(); ++i) {
            for (size_t j = 0; j < other.coeffs.size(); ++j) {
                new_coeffs[i + j] = new_coeffs[i + j] + coeffs[i] * other.coeffs[j];
            }
        }
        coeffs = std::move(new_coeffs);
        trim_zeros();
        return *this;
    }

    Polynomial& operator*=(const T& scalar) {
        if (scalar == T(0)) {
            coeffs.clear();
        } else {
            for (size_t i = 0; i < coeffs.size(); ++i) {
                coeffs[i] = coeffs[i] * scalar;
            }
        }
        return *this;
    }

    Polynomial& operator/=(const Polynomial& divisor) {
        *this = *this / divisor;
        return *this;
    }

    Polynomial& operator%=(const Polynomial& divisor) {
        *this = *this % divisor;
        return *this;
    }

    bool operator==(const Polynomial& other) const {
        if (coeffs.size() != other.coeffs.size()) return false;
        for (size_t i = 0; i < coeffs.size(); ++i) {
            if (coeffs[i] != other.coeffs[i]) return false;
        }
        return true;
    }

    bool operator!=(const Polynomial& other) const {
        return !(*this == other);
    }

    bool operator<(const Polynomial& other) const {
        if (this->degree() != other.degree()) {
            return this->degree() < other.degree();
        }
        if (coeffs.size() != other.coeffs.size()) {
            return coeffs.size() < other.coeffs.size();
        }
        for (int i = coeffs.size() - 1; i >= 0; --i) {
            if (coeffs[i] != other.coeffs[i]) {
                return coeffs[i] < other.coeffs[i];
            }
        }
        return false;
    }

    const std::vector<T>& get_coefficients() const {
        return coeffs;
    }

    bool is_zero() const {
        return coeffs.empty();
    }

    std::string to_string() const {
        if (is_zero()) {
            return "0";
        }
        std::string result;
        for (int i = coeffs.size() - 1; i >= 0; --i) {
            if (coeffs[i] != T(0)) {
                if (!result.empty()) {
                    result += (coeffs[i] > T(0)) ? " + " : " - ";
                    result += std::to_string(std::abs((double)coeffs[i]));
                } else {
                    result += std::to_string((double)coeffs[i]);
                }
                if (i > 0) {
                    result += "*x";
                    if (i > 1) {
                        result += "^" + std::to_string(i);
                    }
                }
            }
        }
        return result;
    }
};

template <typename T>
Polynomial<T> operator+(const Polynomial<T>& lhs, const Polynomial<T>& rhs) {
    Polynomial<T> result(lhs);
    result += rhs;
    return result;
}

template <typename T>
Polynomial<T> operator-(const Polynomial<T>& lhs, const Polynomial<T>& rhs) {
    Polynomial<T> result(lhs);
    result -= rhs;
    return result;
}

template <typename T>
Polynomial<T> operator*(const Polynomial<T>& lhs, const Polynomial<T>& rhs) {
    Polynomial<T> result(lhs);
    result *= rhs;
    return result;
}

template <typename T>
Polynomial<T> operator*(const Polynomial<T>& poly, const T& scalar) {
    Polynomial<T> result(poly);
    result *= scalar;
    return result;
}

template <typename T>
Polynomial<T> operator*(const T& scalar, const Polynomial<T>& poly) {
    return poly * scalar;
}

template <typename T>
Polynomial<T> operator/(const Polynomial<T>& dividend, const Polynomial<T>& divisor) {
    if (divisor.is_zero()) {
        throw std::invalid_argument("Деление на нулевой многочлен");
    }
    if (dividend.degree() < divisor.degree()) {
        return Polynomial<T>();
    }
    Polynomial<T> remainder(dividend);
    Polynomial<T> quotient;
    while (!remainder.is_zero() && remainder.degree() >= divisor.degree()) {
        int deg_diff = remainder.degree() - divisor.degree();
        T leading_coeff = remainder.coefficient(remainder.degree()) / divisor.coefficient(divisor.degree());
        std::vector<T> term_coeffs(deg_diff + 1, T(0));
        term_coeffs[deg_diff] = leading_coeff;
        Polynomial<T> term(term_coeffs);
        quotient += term;
        remainder -= term * divisor;
    }
    return quotient;
}

template <typename T>
Polynomial<T> operator%(const Polynomial<T>& dividend, const Polynomial<T>& divisor) {
    if (divisor.is_zero()) {
        throw std::invalid_argument("Остаток от деления на нулевой многочлен");
    }
    Polynomial<T> remainder(dividend);
    while (!remainder.is_zero() && remainder.degree() >= divisor.degree()) {
        int deg_diff = remainder.degree() - divisor.degree();
        T leading_coeff = remainder.coefficient(remainder.degree()) / divisor.coefficient(divisor.degree());
        std::vector<T> term_coeffs(deg_diff + 1, T(0));
        term_coeffs[deg_diff] = leading_coeff;
        Polynomial<T> term(term_coeffs);
        remainder -= term * divisor;
    }
    return remainder;
}

namespace std {
    template <typename T>
    struct hash<Polynomial<T>> {
        size_t operator()(const Polynomial<T>& poly) const {
            size_t hash_val = 0;
            const auto& coeffs = poly.get_coefficients();
            hash_val ^= std::hash<int>()(poly.degree()) + 0x9e3779b9 + (hash_val << 6) + (hash_val >> 2);
            for (size_t i = 0; i < coeffs.size(); ++i) {
                hash_val ^= std::hash<T>()(coeffs[i]) + 0x9e3779b9 + (hash_val << 6) + (hash_val >> 2);
            }
            return hash_val;
        }
    };
}

vector<Polynomial<double>> read_polynomials_from_file(const string& filename) {
    vector<Polynomial<double>> polynomials;
    ifstream file(filename);

    if (!file.is_open()) {
        throw runtime_error("Не удалось открыть файл: " + filename);
    }

    string line;
    int poly_count = 0;

    while (getline(file, line)) {
        if (line.empty() || line[0] == '#') continue;

        vector<double> coeffs;
        stringstream ss(line);
        double coeff;

        while (ss >> coeff) {
            coeffs.push_back(coeff);
        }

        if (!coeffs.empty()) {
            polynomials.emplace_back(coeffs);
            poly_count++;
        }
    }

    file.close();
    cout << "Прочитано " << poly_count << " многочленов из файла." << endl;
    return polynomials;
}

void print_polynomial(const Polynomial<double>& poly) {
    if (poly.is_zero()) {
        cout << "0";
        return;
    }

    const auto& coeffs = poly.get_coefficients();
    bool first = true;

    for (int i = coeffs.size() - 1; i >= 0; --i) {
        if (coeffs[i] == 0) continue;

        if (!first) {
            cout << (coeffs[i] > 0 ? " + " : " - ");
        } else if (coeffs[i] < 0) {
            cout << "-";
        }

        double abs_coeff = abs(coeffs[i]);
        cout << abs_coeff;

        if (i > 0) {
            cout << "*x";
            if (i > 1) {
                cout << "^" << i;
            }
        }
        first = false;
    }
}

void print_set(const set<Polynomial<double>>& poly_set) {
    cout << "\n set" << endl;
    cout << "Всего элементов: " << poly_set.size() << endl;
    cout << "Сортировка: по возрастанию степени многочлена" << endl;

    int index = 1;
    for (const auto& poly : poly_set) {
        cout << "\n[" << index << "] Степень: " << poly.degree() << " | Многочлен: ";
        print_polynomial(poly);
        cout << endl;
        index++;
    }
    cout << "\n" << endl;
}

void print_unordered_set(const unordered_set<Polynomial<double>>& poly_uset) {
    cout << "\n unordered_set" << endl;
    cout << "Всего элементов: " << poly_uset.size() << endl;

    int index = 1;
    for (const auto& poly : poly_uset) {
        cout << "\n[" << index << "] Степень: " << poly.degree() << " | Многочлен: ";
        print_polynomial(poly);
        cout << endl;
        index++;
    }
    cout << "\n" << endl;
}

int main() {
    setup_russian_locale();

    try {

        vector<Polynomial<double>> polynomials = read_polynomials_from_file("polynomials.txt");

        cout << "\n" << endl;
        for (size_t i = 0; i < polynomials.size(); ++i) {
            cout << "\n[" << (i + 1) << "] Степень: " << polynomials[i].degree() << " | Многочлен: ";
            print_polynomial(polynomials[i]);
            cout << endl;
        }

        set<Polynomial<double>> poly_set(polynomials.begin(), polynomials.end());
        print_set(poly_set);

        unordered_set<Polynomial<double>> poly_uset(polynomials.begin(), polynomials.end());
        print_unordered_set(poly_uset);

        cout << "\n " << endl;
        cout << "Исходное количество многочленов: " << polynomials.size() << endl;
        cout << "Уникальных многочленов в set: " << poly_set.size() << endl;
        cout << "Уникальных многочленов в unordered_set: " << poly_uset.size() << endl;

        if (poly_set.size() != polynomials.size()) {
            cout << "Обнаружено " << (polynomials.size() - poly_set.size()) << " дубликатов" << endl;
        }

    } catch (const exception& e) {
        cerr << "Ошибка: " << e.what() << endl;
        return 1;
    }

    return 0;
}
