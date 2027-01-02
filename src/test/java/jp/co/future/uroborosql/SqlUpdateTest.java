package jp.co.future.uroborosql;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.nullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.fail;

import java.math.BigDecimal;
import java.nio.file.Paths;
import java.sql.JDBCType;
import java.sql.Types;
import java.time.ZonedDateTime;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

import jp.co.future.uroborosql.bean.ProductKey;
import jp.co.future.uroborosql.converter.MapResultSetConverter;
import jp.co.future.uroborosql.exception.UroborosqlRuntimeException;
import jp.co.future.uroborosql.model.Product;
import jp.co.future.uroborosql.testlog.TestAppender;
import jp.co.future.uroborosql.utils.CaseFormat;

public class SqlUpdateTest extends AbstractDbTest {

	/**
	 * SQL実行失敗時の例外ログのバインドパラメータINDEXが実際のバインド位置と一致するテストケース。<br>
	 * IN句で展開されたパラメータは複数のインデックスを消費するため、範囲形式（INDEX[2-3]）で出力されること。
	 */
	@Test
	void testExceptionLogBindParameterIndex() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		var logs = TestAppender.getLogbackLogs(() -> {
			try {
				// 2行のPRODUCT_IDを同じ値に更新して一意制約違反を発生させる
				agent.updateWith("update PRODUCT set PRODUCT_ID = /*newId*/9 where PRODUCT_ID in /*ids*/(0, 1)")
						.param("newId", 9)
						.param("ids", List.of(0, 1))
						.count();
				fail();
			} catch (Exception ex) {
				// OK
			}
		});
		assertThat(logs.stream()
				.anyMatch(log -> log.startsWith("Bind Parameter.[INDEX[1]") && log.contains("name[newId]")),
				is(true));
		assertThat(logs.stream()
				.anyMatch(log -> log.startsWith("Bind Parameter.[INDEX[2-3]") && log.contains("name[ids]")),
				is(true));
	}

	/**
	 * 複数列に対するIN句を使用した更新処理のテストケース。<br>
	 * IN句の前後に別のバインド変数があっても、行値の組み合わせに一致する行のみ更新されること。
	 */
	@Test
	void testUpdateMultiColumnIn() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		var sql = "update PRODUCT set PRODUCT_DESCRIPTION = /*description*/'' "
				+ "where (PRODUCT_ID, PRODUCT_NAME) in /*productKeys*/((0, '商品名0')) and VERSION_NO = /*versionNo*/0";

		// 行値がJavaBeanの場合（PRODUCT_ID:1 と 商品名0 の組み合わせは存在しないため更新されない）
		var updateCount = agent.updateWith(sql)
				.param("description", "Bean更新")
				.param("productKeys", List.of(
						new ProductKey(0, "商品名0"),
						new ProductKey(1, "商品名0")))
				.param("versionNo", 0)
				.count();
		assertThat(updateCount, is(1));
		assertThat(agent.find(Product.class, 0).orElseThrow().getProductDescription(), is("Bean更新"));
		assertThat(agent.find(Product.class, 1).orElseThrow().getProductDescription(), is("1番目の商品"));

		// 行値が配列の場合
		updateCount = agent.updateWith(sql)
				.param("description", "配列更新")
				.param("productKeys", List.of(
						new Object[] { 0, "商品名0" },
						new Object[] { 1, "商品名1" }))
				.param("versionNo", 0)
				.count();
		assertThat(updateCount, is(2));
		assertThat(agent.find(Product.class, 0).orElseThrow().getProductDescription(), is("配列更新"));
		assertThat(agent.find(Product.class, 1).orElseThrow().getProductDescription(), is("配列更新"));
	}

	/**
	 * DB更新処理のテストケース。
	 */
	@Test
	void testExecuteUpdate() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteUpdate.ltsv"));

		var ctx = agent.context().setSqlName("example/selectinsert_product")
				.param("product_id", new BigDecimal("0"), JDBCType.DECIMAL)
				.param("jan_code", "1234567890123", Types.CHAR);

		var updateCount = agent.update(ctx);
		assertThat(updateCount, is(1)); // データの登録に失敗しました。

		// 検証処理
		var expectedDataList = getDataFromFile(Paths.get(
				"src/test/resources/data/expected/SqlAgent", "testExecuteUpdate.ltsv"));
		List<Map<String, Object>> actualDataList = agent.query("example/select_product")
				.param("product_id", List.of(0, 1))
				.stream(new MapResultSetConverter(agent.getSqlConfig(), CaseFormat.LOWER_SNAKE_CASE))
				.collect(Collectors.toList());

		assertThat(actualDataList.toString(), is(expectedDataList.toString()));
	}

	/**
	 * DB更新処理のテストケース。(Fluent API)
	 */
	@Test
	void testUpdateFluent() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteUpdate.ltsv"));

		var updateCount = agent.update("example/selectinsert_product")
				.param("product_id", new BigDecimal("0"), JDBCType.DECIMAL)
				.param("jan_code", "1234567890123", Types.CHAR).count();
		assertThat(updateCount, is(1)); // データの登録に失敗しました。

		// 検証処理
		var expectedDataList = getDataFromFile(Paths.get(
				"src/test/resources/data/expected/SqlAgent", "testExecuteUpdate.ltsv"));
		List<Map<String, Object>> actualDataList = agent.query("example/select_product")
				.param("product_id", List.of(0, 1))
				.stream(new MapResultSetConverter(agent.getSqlConfig(), CaseFormat.LOWER_SNAKE_CASE))
				.collect(Collectors.toList());

		assertThat(actualDataList.toString(), is(expectedDataList.toString()));
	}

	/**
	 * DB更新処理のテストケース。(SupplierでSQLNameを決定)
	 */
	@Test
	void testUpdateSupplier() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteUpdate.ltsv"));

		String productName = null;
		var updateCount = agent
				.update(() -> productName == null ? "example/selectinsert_product" : "example/selectinsert_product2")
				.param("product_id", new BigDecimal("0"))
				.param("product_name", productName)
				.param("jan_code", "1234567890123")
				.count();
		assertThat(updateCount, is(1)); // データの登録に失敗しました。

		// 検証処理
		var expectedDataList = getDataFromFile(Paths.get(
				"src/test/resources/data/expected/SqlAgent", "testExecuteUpdate.ltsv"));
		List<Map<String, Object>> actualDataList = agent.query("example/select_product")
				.param("product_id", List.of(0, 1))
				.stream(new MapResultSetConverter(agent.getSqlConfig(), CaseFormat.LOWER_SNAKE_CASE))
				.collect(Collectors.toList());

		assertThat(actualDataList.toString(), is(expectedDataList.toString()));
	}

	/**
	 * DB複数更新処理(SQLファイル1件)のテストケース。(Fluent API)
	 */
	@Test
	void testUpdatesSingleFileFluent() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteUpdate.ltsv"));

		var updateCount = agent.updateChained("example/selectinsert_product")
				.param("product_id", new BigDecimal("0"))
				.param("jan_code", "1234567890123").count();
		assertThat(updateCount, is(1)); // データの登録に失敗しました。

		// 検証処理
		var expectedDataList = getDataFromFile(Paths.get(
				"src/test/resources/data/expected/SqlAgent", "testExecuteUpdate.ltsv"));
		List<Map<String, Object>> actualDataList = agent.query("example/select_product")
				.param("product_id", List.of(0, 1))
				.stream(new MapResultSetConverter(agent.getSqlConfig(), CaseFormat.LOWER_SNAKE_CASE))
				.collect(Collectors.toList());

		assertThat(actualDataList.toString(), is(expectedDataList.toString()));
	}

	/**
	 * DB複数更新処理(SQLファイルn件)のテストケース.
	 */
	@Test
	void testUpdateChained() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteUpdate.ltsv"));

		var updateCount = agent.updateChained("example/selectinsert_product",
				"example/insert_product_regist_work",
				"example/update_product")
				.param("product_id", new BigDecimal("2"))
				.param("product_name", "商品名2")
				.param("product_kana_name", "ショウヒンメイニ")
				.param("jan_code", "1234567890123")
				.param("product_description", "2番目の商品")
				.param("ins_datetime", ZonedDateTime.now())
				.count();
		assertThat(updateCount, is(1)); // データの登録に失敗しました。

		// 検証処理
		if (agent.find(Product.class, 2).isEmpty()) {
			fail();
		}
		var productRegistWorks = agent.queryWith("select * from product_regist_work")
				.collect();

		assertThat(productRegistWorks.size(), is(2));

		var products = agent.query(Product.class)
				.asc("product_id")
				.collect();
		assertThat(products.get(0).getProductName(), is("商品名1_updated"));
		assertThat(products.get(1).getProductName(), is("商品名0_updated"));
	}

	/**
	 * DB複数更新処理(SQLファイルn件)のテストケース。(Fluent API)<br/>
	 * 最初の更新SQLが複数件を更新する場合
	 */
	@Test
	void testUpdateChainedFirstSQLMultiRowUpdate() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteUpdate.ltsv"));
		agent.update("example/selectinsert_product")
				.param("product_id", new BigDecimal("2"))
				.param("jan_code", "1234567890123")
				.count();

		var updateCount = agent.updateChained(
				"example/update_product",
				"example/selectinsert_product")
				.param("product_id", new BigDecimal("3"))
				.param("jan_code", "1234567890123")
				.count();
		assertThat(updateCount, is(2)); // データの登録に失敗しました。

		// 検証処理
		var products = agent.query(Product.class)
				.asc("product_id")
				.collect();
		assertThat(products.size(), is(3));
		assertThat(products.get(0).getProductName(), is("商品名1_updated"));
		assertThat(products.get(1).getProductName(), is("商品名0_updated"));
		assertThat(products.get(2).getProductName(), is("商品名0"));
	}

	/**
	 * DB更新処理のテストケース(NULLに設定)。
	 */
	@Test
	void testExecuteUpdateToNull() throws Exception {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteUpdate.ltsv"));

		var updateCount = agent
				.updateWith("update product set jan_code = /*jan_code*/ where product_id = /*product_id*/")
				.param("product_id", 1, JDBCType.INTEGER)
				.param("jan_code", null, Types.CHAR)
				.count();
		assertThat(updateCount, is(1)); // データの登録に失敗しました。

		assertThat(agent.queryWith("select jan_code from product where product_id = /*product_id*/")
				.param("product_id", 1, JDBCType.INTEGER)
				.one()
				.get("JAN_CODE"), is(nullValue()));
	}

	/**
	 * SQLファイルが存在しない場合のテストケース。
	 */
	@Test
	void testNotFoundFile() throws Exception {
		Assertions.assertThrowsExactly(UroborosqlRuntimeException.class, () -> {
			var ctx = agent.context().setSqlName("file");
			agent.update(ctx);
		});
	}

	/**
	 * SQLファイルが空文字の場合のテストケース。
	 */
	@Test
	void testSqlNameEmpty() throws Exception {
		Assertions.assertThrowsExactly(IllegalArgumentException.class, () -> {
			agent.update("");
		});
	}

	/**
	 * 更新実行処理のテストケース（SQLがNULLの場合）。
	 */
	@Test
	void testUpdateWithSqlNull() throws Exception {
		Assertions.assertThrowsExactly(IllegalArgumentException.class, () -> {
			agent.updateWith(null);
		});
	}

	/**
	 * 更新実行処理のテストケース（SQLがEmptyの場合）。
	 */
	@Test
	void testUpdateWithSqlEmpty() throws Exception {
		Assertions.assertThrowsExactly(IllegalArgumentException.class, () -> {
			agent.updateWith("");
		});
	}

	/**
	 * 複数SQL更新実行処理のテストケース（引数がEmptyの場合）。
	 */
	@Test
	void testUpdatesSqlNameEmpty() throws Exception {
		Assertions.assertThrowsExactly(IllegalArgumentException.class, () -> {
			agent.updateChained((String[]) null);
		});
	}

	/**
	 * 複数SQL更新実行処理のテストケース（引数で指定したSQLファイルのいずれかが存在しない場合）。
	 */
	@Test
	void testUpdatesNotFoundFile() throws Exception {
		Assertions.assertThrowsExactly(UroborosqlRuntimeException.class, () -> {
			agent.updateChained("example/selectinsert_product", "not_exists_file");
		});
	}

	/**
	 * updateDelegateが指定された場合のテストケース。
	 */
	@Test
	void testUpdateDelegate() throws Exception {
		var update = agent.update("example/selectinsert_product")
				.param("product_id", new BigDecimal("0"), JDBCType.DECIMAL)
				.param("jan_code", "1234567890123", Types.CHAR);
		var ctx = update.context();
		ctx.setUpdateDelegate(context -> 2);

		assertThat(update.count(), is(2));
	}

}