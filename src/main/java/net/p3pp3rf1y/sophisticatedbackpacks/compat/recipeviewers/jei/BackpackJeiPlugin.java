package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.jei;

import mezz.jei.api.IModPlugin;
import mezz.jei.api.JeiPlugin;
import mezz.jei.api.constants.RecipeTypes;
import mezz.jei.api.constants.VanillaTypes;
import mezz.jei.api.gui.builder.IRecipeLayoutBuilder;
import mezz.jei.api.gui.handlers.IGuiContainerHandler;
import mezz.jei.api.gui.ingredient.ICraftingGridHelper;
import mezz.jei.api.helpers.IStackHelper;
import mezz.jei.api.recipe.IFocusGroup;
import mezz.jei.api.recipe.IRecipeManager;
import mezz.jei.api.recipe.RecipeType;
import mezz.jei.api.recipe.category.extensions.vanilla.crafting.ICraftingCategoryExtension;
import mezz.jei.api.recipe.transfer.IRecipeTransferHandlerHelper;
import mezz.jei.api.registration.*;
import mezz.jei.api.runtime.IJeiRuntime;
import net.minecraft.client.renderer.Rect2i;
import net.minecraft.network.chat.Component;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.world.inventory.CrafterMenu;
import net.minecraft.world.inventory.CraftingMenu;
import net.minecraft.world.inventory.MenuType;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.CraftingRecipe;
import net.minecraft.world.item.crafting.RecipeHolder;
import net.minecraft.world.item.crafting.SmithingRecipe;
import net.neoforged.bus.api.EventPriority;
import net.neoforged.neoforge.client.event.RecipesUpdatedEvent;
import net.neoforged.neoforge.common.NeoForge;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.client.gui.BackpackScreen;
import net.p3pp3rf1y.sophisticatedbackpacks.client.gui.BackpackSettingsScreen;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.BackpackContainer;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common.BackpackRecipeViewerDisplays;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common.DyeRecipesMaker;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SleepingUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SmithingBackpackUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedcore.client.gui.SettingsScreen;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.ClientRecipeHelper;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.CraftingDisplaySpec;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.IRecipeViewerDisplayCatalog;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.IRecipeViewerDisplayContext;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.RecipeViewerDisplayCatalog;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.subtypes.PropertyBasedSubtypeInterpreter;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.CorrelatedCraftingJeiTransfer;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.CraftingDisplayCatalogRecipeManagerPlugin;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.GroupedCraftingRecipeCategoryExtension;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.GroupedCraftingRecipeManagerPlugin;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.JeiCraftingContainerRecipeTransferHandlerBase;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.JeiCraftingSpecExtensionRegistrar;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.JeiSettingsGhostIngredientHandler;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.JeiStorageGhostIngredientHandler;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.SmithingSpecCategoryExtension;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.SmithingSpecRecipeManagerPlugin;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.jei.subtypes.JeiSubtypeInterpreter;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.function.Consumer;
import java.util.stream.Collectors;

import static net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common.subtypes.SubtypeInterpreters.getSubtypeInterpreters;

@SuppressWarnings("unused")
@JeiPlugin
public class BackpackJeiPlugin implements IModPlugin {
	private static final ResourceLocation SLEEPING_UPGRADE_RECIPE_ID = SophisticatedBackpacks.getRL("sleeping_upgrade");
	private static final ResourceLocation MATCHING_WOOL_DISPLAY_ID = SophisticatedBackpacks.getRL("sleeping_upgrade_matching_wool");
	private static final ResourceLocation MIXED_WOOL_DISPLAY_ID = SophisticatedBackpacks.getRL("sleeping_upgrade_mixed_wool");

	private static Consumer<IRecipeCatalystRegistration> additionalCatalystRegistrar = registration -> {
	};
	private IRecipeViewerDisplayCatalog catalog = null;

	public BackpackJeiPlugin() {
		NeoForge.EVENT_BUS.addListener(EventPriority.HIGHEST, this::onRecipesUpdated);
	}

	public static void addAdditionalCatalystRegistrar(Consumer<IRecipeCatalystRegistration> additionalCatalystRegistrar) {
		BackpackJeiPlugin.additionalCatalystRegistrar = BackpackJeiPlugin.additionalCatalystRegistrar.andThen(additionalCatalystRegistrar);
	}

	@Override
	public ResourceLocation getPluginUid() {
		return ResourceLocation.fromNamespaceAndPath(SophisticatedBackpacks.MOD_ID, "default");
	}

	@Override
	public void registerItemSubtypes(ISubtypeRegistration registration) {
		getSubtypeInterpreters().forEach((item, subtypeInterpreter) -> registration.registerSubtypeInterpreter(VanillaTypes.ITEM_STACK, item,
				JeiSubtypeInterpreter.of(subtypeInterpreter)));
	}

	@Override
	public void registerGuiHandlers(IGuiHandlerRegistration registration) {
		registration.addGuiContainerHandler(BackpackScreen.class, new IGuiContainerHandler<>() {
			@Override
			public List<Rect2i> getGuiExtraAreas(BackpackScreen gui) {
				// noinspection ConstantValue
				if (gui.getUpgradeSettingsControl() == null) {
					return new ArrayList<>(); // when CarryOn cancels opening of the screen it doesn't seem to cancel the even going to JEI and then control is
												// null here
				}

				List<Rect2i> ret = new ArrayList<>();
				gui.getUpgradeSlotsRectangle().ifPresent(ret::add);
				ret.addAll(gui.getUpgradeSettingsControl().getTabRectangles());
				gui.getSortButtonsRectangle().ifPresent(ret::add);
				return ret;
			}
		});

		registration.addGuiContainerHandler(BackpackSettingsScreen.class, new IGuiContainerHandler<>() {
			@Override
			public List<Rect2i> getGuiExtraAreas(BackpackSettingsScreen gui) {
				return new ArrayList<>(gui.getExtendedControlsRectangles());
			}
		});

		registration.addGhostIngredientHandler(BackpackScreen.class, new JeiStorageGhostIngredientHandler<>());
		registration.addGhostIngredientHandler(SettingsScreen.class, new JeiSettingsGhostIngredientHandler<>());
	}

	@Override
	public void registerRecipes(IRecipeRegistration registration) {
		IRecipeViewerDisplayCatalog catalog = getCatalog();
		registration.addRecipes(RecipeTypes.CRAFTING, catalog.getCraftingRecipes());
		registration.addRecipes(RecipeTypes.CRAFTING,
				catalog.getGlobalCraftingDisplays().stream()
						.filter(view -> view.spec().hasCorrelatedVariants() && !view.spec().id().equals(MIXED_WOOL_DISPLAY_ID))
						.filter(view -> view.spec().id().equals(SLEEPING_UPGRADE_RECIPE_ID) || !view.spec().replacedRecipeIds().contains(view.spec().id()))
						.map(view -> {
							RecipeHolder<CraftingRecipe> holder = view.spec().recipeHolder(view.variants());
							return holder.id().equals(SLEEPING_UPGRADE_RECIPE_ID) ? new RecipeHolder<>(MATCHING_WOOL_DISPLAY_ID, holder.value()) : holder;
						}).toList());
	}

	@Override
	public void onRuntimeAvailable(IJeiRuntime runtime) {
		Set<ResourceLocation> candidateIds = getCatalog().getGlobalCraftingDisplays().stream()
				.filter(view -> view.spec().hasCorrelatedVariants() && view.variants().stream().anyMatch(variant -> variant.recipeId().isPresent()))
				.map(view -> view.spec().id()).collect(Collectors.toSet());
		if (candidateIds.isEmpty()) {
			return;
		}
		IRecipeManager recipeManager = runtime.getRecipeManager();
		List<RecipeHolder<CraftingRecipe>> recipes = recipeManager.createRecipeLookup(RecipeTypes.CRAFTING).get().toList();
		Set<ResourceLocation> groupedRecipeIds = recipes.stream().filter(recipe -> candidateIds.contains(recipe.id())).map(RecipeHolder::value)
				.filter(CraftingDisplaySpec.SpecShapelessRecipe.class::isInstance).map(CraftingDisplaySpec.SpecShapelessRecipe.class::cast)
				.flatMap(recipe -> recipe.spec().replacedRecipeIds().stream()).collect(Collectors.toSet());
		recipeManager.hideRecipes(RecipeTypes.CRAFTING, recipes.stream().filter(recipe -> groupedRecipeIds.contains(recipe.id())).toList());
	}

	@Override
	public void registerVanillaCategoryExtensions(IVanillaCategoryExtensionRegistration registration) {
		GroupedCraftingRecipeCategoryExtension.registerOnce(registration);
		JeiCraftingSpecExtensionRegistrar.registerCraftingSpecExtensions(registration, this::getCatalog, stack -> stack.getItem() instanceof BackpackItem);
		registration.getCraftingCategory().addExtension(SleepingUpgradeRecipe.class, new ICraftingCategoryExtension<SleepingUpgradeRecipe>() {
			@Override
			public boolean isHandled(RecipeHolder<SleepingUpgradeRecipe> holder) {
				return holder.id().equals(SLEEPING_UPGRADE_RECIPE_ID);
			}

			@Override
			public void setRecipe(RecipeHolder<SleepingUpgradeRecipe> holder, IRecipeLayoutBuilder builder, ICraftingGridHelper grid, IFocusGroup focuses) {
				SleepingUpgradeRecipe recipe = holder.value();
				grid.createAndSetIngredients(builder, recipe.getIngredients(), recipe.getWidth(), recipe.getHeight());
				grid.createAndSetOutputs(builder, List.of(ClientRecipeHelper.getResultItem(recipe))).addRichTooltipCallback((slot, tooltip) -> {
					tooltip.add(Component.translatable("jei.sophisticatedbackpacks.sleeping_upgrade.mixed_wool"));
					tooltip.add(Component.translatable("jei.sophisticatedbackpacks.sleeping_upgrade.matching_wool"));
				});
			}

			@Override
			public int getWidth(RecipeHolder<SleepingUpgradeRecipe> holder) {
				return holder.value().getWidth();
			}

			@Override
			public int getHeight(RecipeHolder<SleepingUpgradeRecipe> holder) {
				return holder.value().getHeight();
			}
		});
		registration.getSmithingCategory().addExtension(SmithingBackpackUpgradeRecipe.class, new SmithingSpecCategoryExtension<>(
				recipe -> getCatalog().getSmithingDisplaySpecReplacing(recipe).orElseThrow(), stack -> stack.getItem() instanceof BackpackItem));
	}

	@Override
	public void registerAdvanced(IAdvancedRegistration registration) {
		registration.addTypedRecipeManagerPlugin(RecipeTypes.CRAFTING, new GroupedCraftingRecipeManagerPlugin(() -> getCatalog().getGroupedCraftingSpecs(),
				DyeRecipesMaker::canShowDyeUsagesFor, DyeRecipesMaker::canShowDyeRecipesFor));
		registration.addTypedRecipeManagerPlugin(RecipeTypes.CRAFTING,
				new CraftingDisplayCatalogRecipeManagerPlugin(this::getCatalog, stack -> stack.getItem() instanceof BackpackItem));
		registration.addTypedRecipeManagerPlugin(RecipeTypes.SMITHING,
				new SmithingSpecRecipeManagerPlugin(this::getCatalog, BackpackRecipeViewerDisplays::needsSyntheticSmithingDisplay));
	}

	private IRecipeViewerDisplayCatalog getCatalog() {
		if (catalog == null) {
			catalog = createCatalog(getSubtypeInterpreters());
		}
		return catalog;
	}

	private void onRecipesUpdated(RecipesUpdatedEvent event) {
		catalog = null;
	}

	private static IRecipeViewerDisplayCatalog createCatalog(Map<Item, PropertyBasedSubtypeInterpreter> subtypeInterpreters) {
		IRecipeViewerDisplayCatalog catalog = new RecipeViewerDisplayCatalog();
		IRecipeViewerDisplayContext context = stack -> Optional.ofNullable(subtypeInterpreters.get(stack.getItem()));
		BackpackRecipeViewerDisplays.register(catalog, context);
		return catalog;
	}

	@Override
	public void registerRecipeCatalysts(IRecipeCatalystRegistration registration) {
		registration.addRecipeCatalyst(new ItemStack(ModItems.CRAFTING_UPGRADE.get()), RecipeTypes.CRAFTING);
		registration.addRecipeCatalyst(new ItemStack(ModItems.STONECUTTER_UPGRADE.get()), RecipeTypes.STONECUTTING);
		registration.addRecipeCatalyst(new ItemStack(ModItems.SMITHING_UPGRADE.get()), RecipeTypes.SMITHING);
		additionalCatalystRegistrar.accept(registration);
	}

	@Override
	public void registerRecipeTransferHandlers(IRecipeTransferRegistration registration) {
		CorrelatedCraftingJeiTransfer.registerVanillaHandler(registration, CraftingMenu.class, MenuType.CRAFTING, 1, 10);
		CorrelatedCraftingJeiTransfer.registerVanillaHandler(registration, CrafterMenu.class, MenuType.CRAFTER_3x3, 0, 9);
		IRecipeTransferHandlerHelper handlerHelper = registration.getTransferHelper();
		IStackHelper stackHelper = registration.getJeiHelpers().getStackHelper();
		registration.addRecipeTransferHandler(
				new JeiCraftingContainerRecipeTransferHandlerBase<BackpackContainer, RecipeHolder<CraftingRecipe>>(handlerHelper, stackHelper) {
					@Override
					public Class<BackpackContainer> getContainerClass() {
						return BackpackContainer.class;
					}

					@Override
					public RecipeType<RecipeHolder<CraftingRecipe>> getRecipeType() {
						return RecipeTypes.CRAFTING;
					}
				}, RecipeTypes.CRAFTING);

		registration.addRecipeTransferHandler(
				new JeiCraftingContainerRecipeTransferHandlerBase<BackpackContainer, RecipeHolder<SmithingRecipe>>(handlerHelper, stackHelper) {
					@Override
					public Class<BackpackContainer> getContainerClass() {
						return BackpackContainer.class;
					}

					@Override
					public RecipeType<RecipeHolder<SmithingRecipe>> getRecipeType() {
						return RecipeTypes.SMITHING;
					}
				}, RecipeTypes.SMITHING);
	}
}
