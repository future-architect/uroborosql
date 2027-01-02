package jp.co.future.uroborosql;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.not;
import static org.hamcrest.CoreMatchers.nullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.fail;

import java.nio.file.Paths;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;

import jp.co.future.uroborosql.bean.ProductKey;
import jp.co.future.uroborosql.exception.DataNonUniqueException;
import jp.co.future.uroborosql.exception.ParameterNotFoundRuntimeException;
import jp.co.future.uroborosql.exception.UroborosqlRuntimeException;
import jp.co.future.uroborosql.exception.UroborosqlSQLException;
import jp.co.future.uroborosql.model.Product;

public class SqlEntityQueryTest extends AbstractDbTest {

	@Test
	void testCollect() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		var products = agent.query(Product.class)
				.in("product_id", 0, 1)
				.collect();

		products.forEach(p -> {
			assertThat(p.getProductId(), is(not(nullValue())));
			assertThat(p.getProductName(), is(not(nullValue())));
			assertThat(p.getProductKanaName(), is(not(nullValue())));
			assertThat(p.getJanCode(), is(not(nullValue())));
			assertThat(p.getProductDescription(), is(not(nullValue())));
			assertThat(p.getInsDatetime(), is(not(nullValue())));
			assertThat(p.getUpdDatetime(), is(not(nullValue())));
			assertThat(p.getVersionNo(), is(not(nullValue())));
		});
		assertThat(products.size(), is(2));
	}

	/**
	 * 複数列に対するin条件のテストケース。<br>
	 * キーBeanのフィールド宣言順（productId, productName）で行値の組み合わせ判定が行われること。
	 */
	@Test
	void testCollectMultiColumnIn() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		// 両列とも一致する2行が取得できる
		var products = agent.query(Product.class)
				.in(List.of(new ProductKey(0, "商品名0"), new ProductKey(1, "商品名1")))
				.collect();
		assertThat(products.size(), is(2));
		assertThat(products.get(0).getProductId(), is(0));
		assertThat(products.get(1).getProductId(), is(1));

		// 列単位ではなく行値の組み合わせで判定されること（PRODUCT_ID:1 と 商品名0 の組み合わせは存在しない）
		products = agent.query(Product.class)
				.in(List.of(new ProductKey(0, "商品名0"), new ProductKey(1, "商品名0")))
				.collect();
		assertThat(products.size(), is(1));
		assertThat(products.get(0).getProductId(), is(0));
	}

	/**
	 * 複数列に対するnot in条件のテストケース。
	 */
	@Test
	void testCollectMultiColumnNotIn() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		var products = agent.query(Product.class)
				.notIn(List.of(new ProductKey(0, "商品名0")))
				.collect();
		assertThat(products.size(), is(1));
		assertThat(products.get(0).getProductId(), is(1));
	}

	/**
	 * 複数列に対するin条件と他の条件の組み合わせのテストケース。
	 */
	@Test
	void testCollectMultiColumnInWithOtherCondition() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		// 単一列条件との組み合わせ
		var products = agent.query(Product.class)
				.in(List.of(new ProductKey(0, "商品名0"), new ProductKey(1, "商品名1")))
				.equal("janCode", "1234567890124")
				.collect();
		assertThat(products.size(), is(1));
		assertThat(products.get(0).getProductId(), is(1));

		// ソート・件数制限との組み合わせ
		products = agent.query(Product.class)
				.in(List.of(new ProductKey(0, "商品名0"), new ProductKey(1, "商品名1")))
				.desc("productId")
				.limit(1)
				.collect();
		assertThat(products.size(), is(1));
		assertThat(products.get(0).getProductId(), is(1));
	}

	/**
	 * 複数列に対するin条件が失敗するテストケース。
	 */
	@Test
	void testCollectMultiColumnInAbnormal() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		// 空のリスト
		try {
			agent.query(Product.class)
					.in(List.of())
					.collect();
			fail();
		} catch (ParameterNotFoundRuntimeException ex) {
			// OK
		}

		// テーブルに存在しない列をフィールドに持つBean
		try {
			agent.query(Product.class)
					.in(List.of(new NoMatchColumnKey(0, "商品名0")))
					.collect();
			fail();
		} catch (UroborosqlRuntimeException ex) {
			// OK
		}

		// 要素の型が混在するリスト
		try {
			agent.query(Product.class)
					.in(List.of(new ProductKey(0, "商品名0"), new NoMatchColumnKey(1, "商品名1")))
					.collect();
			fail();
		} catch (UroborosqlRuntimeException ex) {
			// OK
		}
	}

	/**
	 * 複数列に対するin条件に、1回しか走査できないIterable（Stream由来）を指定できること。
	 */
	@Test
	void testCollectMultiColumnInWithOneShotIterable() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		Iterable<ProductKey> keys = Stream.of(new ProductKey(0, "商品名0"), new ProductKey(1, "商品名1"))::iterator;
		var products = agent.query(Product.class)
				.in(keys)
				.collect();
		assertThat(products.size(), is(2));
	}

	/**
	 * 複数列に対するin条件に非staticな内部クラスのキーBeanを指定しても、合成フィールド（this$0）が列として扱われないこと。
	 */
	@Test
	void testCollectMultiColumnInWithInnerClassBean() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		var products = agent.query(Product.class)
				.in(List.of(new InnerProductKey(0, "商品名0")))
				.collect();
		assertThat(products.size(), is(1));
		assertThat(products.get(0).getProductId(), is(0));
	}

	/**
	 * 非staticな内部クラスのキーBean（合成フィールド this$0 を持つ）
	 */
	private class InnerProductKey {
		@SuppressWarnings("unused")
		final Integer productId;
		@SuppressWarnings("unused")
		final String productName;

		InnerProductKey(final Integer productId, final String productName) {
			this.productId = productId;
			this.productName = productName;
		}
	}

	/**
	 * テーブルに存在しない列（noMatchColumn）をフィールドに持つキーBean
	 */
	private static class NoMatchColumnKey {
		@SuppressWarnings("unused")
		final Integer productId;
		@SuppressWarnings("unused")
		final String noMatchColumn;

		NoMatchColumnKey(final Integer productId, final String noMatchColumn) {
			this.productId = productId;
			this.noMatchColumn = noMatchColumn;
		}
	}

	@Test
	void testStream() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		agent.query(Product.class)
				.in("product_id", 0, 1)
				.stream().forEach(p -> {
					assertThat(p.getProductId(), is(not(nullValue())));
					assertThat(p.getProductName(), is(not(nullValue())));
					assertThat(p.getProductKanaName(), is(not(nullValue())));
					assertThat(p.getJanCode(), is(not(nullValue())));
					assertThat(p.getProductDescription(), is(not(nullValue())));
					assertThat(p.getInsDatetime(), is(not(nullValue())));
					assertThat(p.getUpdDatetime(), is(not(nullValue())));
					assertThat(p.getVersionNo(), is(not(nullValue())));
				});
		assertThat(agent.query(Product.class).in("product_id", 0, 1).count(), is(2L));
	}

	@Test
	void testFirst() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		var product = agent.query(Product.class)
				.in("product_id", 0, 1)
				.first();

		assertThat(product.isPresent(), is(true));

		product.ifPresent(p -> {
			assertThat(p.getProductId(), is(not(nullValue())));
			assertThat(p.getProductName(), is(not(nullValue())));
			assertThat(p.getProductKanaName(), is(not(nullValue())));
			assertThat(p.getJanCode(), is(not(nullValue())));
			assertThat(p.getProductDescription(), is(not(nullValue())));
			assertThat(p.getInsDatetime(), is(not(nullValue())));
			assertThat(p.getUpdDatetime(), is(not(nullValue())));
			assertThat(p.getVersionNo(), is(not(nullValue())));
		});

		var empty = agent.query(Product.class)
				.in("product_id", 10)
				.first();

		assertThat(empty.isPresent(), is(false));
	}

	@Test
	void testOne() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		try {
			agent.query(Product.class).in("product_id", 0, 1)
					.one();
			fail();
		} catch (DataNonUniqueException ex) {
			// OK
		}

		var product = agent.query(Product.class)
				.in("product_id", 0)
				.one();

		assertThat(product.isPresent(), is(true));

		product.ifPresent(p -> {
			assertThat(p.getProductId(), is(not(nullValue())));
			assertThat(p.getProductName(), is(not(nullValue())));
			assertThat(p.getProductKanaName(), is(not(nullValue())));
			assertThat(p.getJanCode(), is(not(nullValue())));
			assertThat(p.getProductDescription(), is(not(nullValue())));
			assertThat(p.getInsDatetime(), is(not(nullValue())));
			assertThat(p.getUpdDatetime(), is(not(nullValue())));
			assertThat(p.getVersionNo(), is(not(nullValue())));
		});

		var empty = agent.query(Product.class)
				.in("product_id", 10)
				.one();

		assertThat(empty.isPresent(), is(false));
	}

	@Test
	void testCollectParam() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		var products = agent.query(Product.class)
				.equal("productId", 0)
				.collect();

		products.forEach(p -> {
			assertThat(p.getProductId(), is(not(nullValue())));
			assertThat(p.getProductName(), is(not(nullValue())));
			assertThat(p.getProductKanaName(), is(not(nullValue())));
			assertThat(p.getJanCode(), is(not(nullValue())));
			assertThat(p.getProductDescription(), is(not(nullValue())));
			assertThat(p.getInsDatetime(), is(not(nullValue())));
			assertThat(p.getUpdDatetime(), is(not(nullValue())));
			assertThat(p.getVersionNo(), is(not(nullValue())));
		});
		assertThat(products.size(), is(1));
	}

	@Test
	void testSelect() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		// camel case
		var productName = agent.query(Product.class)
				.equal("product_id", 1)
				.select("productName", String.class)
				.findFirst()
				.orElseThrow();
		assertThat(productName, is("商品名1"));

		// snake case
		var janCode = agent.query(Product.class)
				.equal("product_id", 1)
				.select("jan_code", String.class)
				.findFirst()
				.orElseThrow();
		assertThat(janCode, is("1234567890124"));

		// multiple case
		List<String> productNames = agent.query(Product.class)
				.select("productName", String.class)
				.collect(Collectors.toList());
		assertThat(productNames.size(), is(2));
		assertThat(productNames.get(0), is("商品名0"));
		assertThat(productNames.get(1), is("商品名1"));

		// exception case
		try {
			agent.query(Product.class)
					.equal("product_id", 1)
					.select("noMatchField", String.class);
			fail();
		} catch (UroborosqlRuntimeException ex) {
			assertThat(ex.getMessage(), is("field:noMatchField not found in Product."));
		} catch (Exception ex) {
			fail();
		}
	}

	@Test
	void testIncludeColumns() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		// 通常の検索
		var product = agent.query(Product.class)
				.equal("product_id", 1)
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// 引数なし　（カラムの絞り込みなし）
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.includeColumns()
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		//　null指定　（カラムの絞り込みなし）
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.includeColumns((String[]) null)
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// productIdのみ
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.includeColumns("productId")
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is(nullValue()));
		assertThat(product.getProductKanaName(), is(nullValue()));
		assertThat(product.getJanCode(), nullValue());
		assertThat(product.getProductDescription(), nullValue());
		assertThat(product.getInsDatetime(), nullValue());
		assertThat(product.getUpdDatetime(), nullValue());
		assertThat(product.getVersionNo(), nullValue());

		// productId, productName
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.includeColumns("productId", "productName")
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is(nullValue()));
		assertThat(product.getJanCode(), nullValue());
		assertThat(product.getProductDescription(), nullValue());
		assertThat(product.getInsDatetime(), nullValue());
		assertThat(product.getUpdDatetime(), nullValue());
		assertThat(product.getVersionNo(), nullValue());

		// productName (先頭カラムを含まない)
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.includeColumns("productName")
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), nullValue());
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is(nullValue()));
		assertThat(product.getJanCode(), nullValue());
		assertThat(product.getProductDescription(), nullValue());
		assertThat(product.getInsDatetime(), nullValue());
		assertThat(product.getUpdDatetime(), nullValue());
		assertThat(product.getVersionNo(), nullValue());

		// 片方存在しないカラムの指定（存在するカラムのみで絞り込み）
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.includeColumns("productId1", "productName")
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), nullValue());
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is(nullValue()));
		assertThat(product.getJanCode(), nullValue());
		assertThat(product.getProductDescription(), nullValue());
		assertThat(product.getInsDatetime(), nullValue());
		assertThat(product.getUpdDatetime(), nullValue());
		assertThat(product.getVersionNo(), nullValue());

		try {
			// すべて存在しないカラムの指定
			product = agent.query(Product.class)
					.equal("product_id", 1)
					.includeColumns("productId1", "productName1") // 存在しないカラム名
					.first()
					.orElseThrow(UroborosqlSQLException::new);
			fail();
		} catch (UroborosqlRuntimeException ex) {
			assertThat(ex.getMessage(), is("None of the includeColumns matches the column name."));
		}
	}

	@Test
	void testExcludeColumns() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		// 通常の検索
		var product = agent.query(Product.class)
				.equal("product_id", 1)
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// 引数なし（絞り込み無し）
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.excludeColumns()
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// null指定（絞り込み無し）
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.excludeColumns((String[]) null)
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// janCodeのみ
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.excludeColumns("janCode")
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is(nullValue()));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// productId, productName
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.excludeColumns("productId", "productName")
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(nullValue()));
		assertThat(product.getProductName(), is(nullValue()));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// productId (先頭カラム)
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.excludeColumns("productId")
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), nullValue());
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// 片方存在しないカラムを指定　（存在するカラムで絞り込み）
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.excludeColumns("productId1", "productName") // 存在しないカラム
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is(nullValue()));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));

		// すべて存在しないカラムを指定　（全カラム取得される）
		product = agent.query(Product.class)
				.equal("product_id", 1)
				.excludeColumns("productId1", "productName1") // 存在しないカラム
				.first()
				.orElseThrow(UroborosqlSQLException::new);

		assertThat(product, not(nullValue()));
		assertThat(product.getProductId(), is(1));
		assertThat(product.getProductName(), is("商品名1"));
		assertThat(product.getProductKanaName(), is("ショウヒンメイイチ"));
		assertThat(product.getJanCode(), is("1234567890124"));
		assertThat(product.getProductDescription(), is("1番目の商品"));
		assertThat(product.getInsDatetime(), not(nullValue()));
		assertThat(product.getUpdDatetime(), not(nullValue()));
		assertThat(product.getVersionNo(), is(0));
	}

	@Test
	void testOptimizerHints() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		var products = agent.query(Product.class)
				.hint("IX_PRODUCT")
				.collect();
		assertThat(products.size(), is(2));
	}

	@Test
	void testContextAttrs() {
		var query = agent.query(Product.class);
		query.contextAttrs().put("dummyValue", Integer.MAX_VALUE);
		assertThat(query.contextAttrs().get("dummyValue"), is(Integer.MAX_VALUE));
	}

}
