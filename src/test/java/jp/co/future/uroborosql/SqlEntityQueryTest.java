package jp.co.future.uroborosql;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.not;
import static org.hamcrest.CoreMatchers.nullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.fail;

import java.nio.file.Paths;
import java.util.List;
import java.util.stream.Collectors;

import org.junit.jupiter.api.Test;

import jp.co.future.uroborosql.exception.DataNonUniqueException;
import jp.co.future.uroborosql.exception.UroborosqlRuntimeException;
import jp.co.future.uroborosql.exception.UroborosqlSQLException;
import jp.co.future.uroborosql.model.Product;
import jp.co.future.uroborosql.parameter.ArrayBindValue;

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

	/**
	 * 配列バインドをサポートしないDBでは、inArray / notInArray が in / notIn と同じ結果になること（in句へのフォールバック）
	 */
	@Test
	void testInArrayFallback() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		assertThat(config.getDialect().supportsArrayBind(), is(false));

		var all = agent.query(Product.class).count();
		assertThat(agent.query(Product.class).inArray("product_id", 0, 1).count(), is(2L));
		assertThat(agent.query(Product.class).inArray("product_id", List.of(0, 1)).count(), is(2L));
		assertThat(agent.query(Product.class).notInArray("product_id", 0, 1).count(), is(all - 2));
		assertThat(agent.query(Product.class).notInArray("product_id", List.of(0, 1)).count(), is(all - 2));

		var sqls = new java.util.ArrayList<String>();
		config.getEventListenerHolder().addAfterSqlQueryListener(
				evt -> sqls.add(evt.getExecutionContext().getExecutableSql()));
		assertThat(agent.query(Product.class).inArray("product_id", 0, 1).notInArray("product_name", "dummy").count(), is(2L));
		var sql = sqls.get(sqls.size() - 1);
		assertThat(sql, sql.contains("ANY"), is(false));
		assertThat(sql, sql.contains("IN (?, ?)/*_productId.valueList*/"), is(true));
		assertThat(sql, sql.contains("NOT IN (?)/*_productName.valueList*/"), is(true));
	}

	/**
	 * inArray / notInArray が、値の数によらずバインドパラメータ1つの条件を生成すること
	 */
	@Test
	void testInArrayConditionString() {
		var value = new ArrayBindValue("int4", new Object[] { 0, 1 });

		var inArray = new AbstractExtractionCondition.InArray("product_id", value);
		assertThat(inArray.toConditionString(), is(" = ANY(/*_productId.valueArray*/)"));
		assertThat(inArray.getValueArray(), is(value));

		var notInArray = new AbstractExtractionCondition.NotInArray("product_id", value);
		assertThat(notInArray.toConditionString(), is(" <> ALL(/*_productId.valueArray*/)"));
		assertThat(notInArray.getValueArray(), is(value));
	}

	@Test
	void testContextAttrs() {
		var query = agent.query(Product.class);
		query.contextAttrs().put("dummyValue", Integer.MAX_VALUE);
		assertThat(query.contextAttrs().get("dummyValue"), is(Integer.MAX_VALUE));
	}

}
